use std::cell::LazyCell;

use comemo::{Track, Tracked, TrackedMut};
use ecow::EcoVec;
use typst_library::diag::{SourceResult, bail, warning};
use typst_library::engine::{Engine, Route, Sink, Traced};
use typst_library::foundations::{Packed, Resolve, Smart, StyleChain, Styles};
use typst_library::introspection::{
    Introspector, Location, Locator, LocatorLink, SplitLocator, Tag, TagElem,
};
use typst_library::layout::{
    Abs, AlignElem, Alignment, Axes, BlockElem, ColbreakElem, FixedAlignment, FlushElem,
    Fr, Frame, FrameParent, Inherit, PagebreakElem, PlaceElem, PlacementScope, Ratio,
    Region, Regions, Rel, Size, Sizing, Spacing, VElem,
};
use typst_library::model::ParElem;
use typst_library::routines::Pair;
use typst_library::text::TextElem;
use typst_library::{Library, World};
use typst_utils::{LazyHash, Protected, SliceExt};

use super::{
    BlockState, BlockStep, FlowCx, FlowMode, cost, layout_multi_block,
    layout_single_block,
};
use crate::inline::ParSituation;
use crate::modifiers::layout_and_modify;

/// Collects all elements of the flow into prepared children. These are much
/// simpler to handle than the raw elements.
///
/// The prepared children don't borrow from the realized content, so that they
/// can outlive it: Their styles are stored relative to the `shared` styles,
/// which all children's styles must extend, and their locators by their local
/// hash.
#[typst_macros::time]
pub fn collect<'a>(
    engine: &mut Engine,
    children: &[Pair<'a>],
    locator: Locator<'a>,
    shared: StyleChain<'a>,
    base: Size,
    expand: bool,
    mode: FlowMode,
) -> SourceResult<Vec<Child>> {
    Collector {
        engine,
        locator: locator.split(),
        shared: shared.links().count(),
        relative: None,
        base,
        expand,
        output: Vec::with_capacity(children.len()),
        par_situation: ParSituation::First,
    }
    .run(children, mode)
}

/// State for collection.
struct Collector<'a, 'x, 'y> {
    engine: &'x mut Engine<'y>,
    base: Size,
    expand: bool,
    locator: SplitLocator<'a>,
    /// The number of links of the shared style chain.
    shared: usize,
    /// The styles for which [`Self::relative`] was last called with the result.
    relative: Option<(StyleChain<'a>, Styles)>,
    output: Vec<Child>,
    par_situation: ParSituation,
}

impl<'a> Collector<'a, '_, '_> {
    /// Perform the collection.
    fn run(mut self, children: &[Pair<'a>], mode: FlowMode) -> SourceResult<Vec<Child>> {
        // Extract leading and trailing tags.
        let (start, end) = children.split_prefix_suffix(|(c, _)| c.is::<TagElem>());
        let inner = &children[start..end];

        for (c, _) in &children[..start] {
            let elem = c.to_packed::<TagElem>().unwrap();
            self.output.push(Child::Tag(elem.tag.clone()));
        }

        match mode {
            FlowMode::Root | FlowMode::Block => self.run_block(inner)?,
            FlowMode::Inline => self.run_inline(inner)?,
        }

        for (c, _) in &children[end..] {
            let elem = c.to_packed::<TagElem>().unwrap();
            self.output.push(Child::Tag(elem.tag.clone()));
        }

        Ok(self.output)
    }

    /// Perform collection for block-level children.
    fn run_block(&mut self, children: &[Pair<'a>]) -> SourceResult<()> {
        for &(child, styles) in children {
            if let Some(elem) = child.to_packed::<TagElem>() {
                self.output.push(Child::Tag(elem.tag.clone()));
            } else if let Some(elem) = child.to_packed::<VElem>() {
                self.v(elem, styles);
            } else if let Some(elem) = child.to_packed::<ParElem>() {
                self.par(elem, styles)?;
            } else if let Some(elem) = child.to_packed::<BlockElem>() {
                let alone = children.len() == 1;
                self.block(elem, styles, alone);
            } else if let Some(elem) = child.to_packed::<PlaceElem>() {
                self.place(elem, styles)?;
            } else if child.is::<FlushElem>() {
                self.output.push(Child::Flush);
            } else if let Some(elem) = child.to_packed::<ColbreakElem>() {
                self.output.push(Child::Break(elem.weak.get(styles)));
                self.par_situation = ParSituation::First;
            } else if child.is::<PagebreakElem>() {
                bail!(
                    child.span(), "pagebreaks are not allowed inside of containers";
                    hint: "try using a `#colbreak()` instead";
                );
            } else {
                self.engine.sink.warn(warning!(
                    child.span(),
                    "{} was ignored during paged export",
                    child.func().name(),
                ));
            }
        }
        Ok(())
    }

    /// Perform collection for inline-level children.
    fn run_inline(&mut self, children: &[Pair<'a>]) -> SourceResult<()> {
        // Compute the shared styles.
        let styles = StyleChain::trunk_from_pairs(children).unwrap_or_default();

        // Layout the lines.
        let lines = crate::inline::layout_inline(
            self.engine,
            children,
            &mut self.locator,
            styles,
            self.base,
            self.expand,
        )?
        .into_frames();

        let leading = styles.resolve(ParElem::leading);
        self.lines(lines, leading, styles);

        Ok(())
    }

    /// Collect vertical spacing into a relative or fractional child.
    fn v(&mut self, elem: &'a Packed<VElem>, styles: StyleChain<'a>) {
        self.output.push(match elem.amount {
            Spacing::Rel(rel) => {
                Child::Rel(rel.resolve(styles), elem.weak.get(styles) as u8)
            }
            Spacing::Fr(fr) => Child::Fr(fr, elem.weak.get(styles) as u8),
        });
    }

    /// Collect a paragraph into [`LineChild`]ren. This already performs line
    /// layout since it is not dependent on the concrete regions.
    fn par(
        &mut self,
        elem: &'a Packed<ParElem>,
        styles: StyleChain<'a>,
    ) -> SourceResult<()> {
        let lines = crate::inline::layout_par(
            elem,
            self.engine,
            self.locator.next(&elem.span()),
            styles,
            self.base,
            self.expand,
            self.par_situation,
        )?
        .into_frames();

        let spacing = elem.spacing.resolve(styles);
        let leading = elem.leading.resolve(styles);

        self.output.push(Child::Rel(spacing.into(), 4));

        self.lines(lines, leading, styles);

        self.output.push(Child::Rel(spacing.into(), 4));
        self.par_situation = ParSituation::Consecutive;

        Ok(())
    }

    /// Collect laid-out lines.
    fn lines(&mut self, lines: Vec<Frame>, leading: Abs, styles: StyleChain<'a>) {
        let align = styles.resolve(AlignElem::alignment);
        let costs = styles.get(TextElem::costs);

        // Determine whether to prevent widow and orphans.
        let len = lines.len();
        let prevent_orphans =
            costs.orphan() > Ratio::zero() && len >= 2 && !lines[1].is_empty();
        let prevent_widows =
            costs.widow() > Ratio::zero() && len >= 2 && !lines[len - 2].is_empty();
        let prevent_all = len == 3 && prevent_orphans && prevent_widows;

        // Store the heights of lines at the edges because we'll potentially
        // need these later when `lines` is already moved.
        let height_at = |i| lines.get(i).map(Frame::height).unwrap_or_default();
        let front_1 = height_at(0);
        let front_2 = height_at(1);
        let back_2 = height_at(len.saturating_sub(2));
        let back_1 = height_at(len.saturating_sub(1));

        for (i, frame) in lines.into_iter().enumerate() {
            if i > 0 {
                self.output.push(Child::Rel(leading.into(), 5));
            }

            // To prevent widows and orphans, we require enough space for
            // - all lines if it's just three
            // - the first two lines if we're at the first line
            // - the last two lines if we're at the second to last line
            let need = if prevent_all && i == 0 {
                front_1 + leading + front_2 + leading + back_1
            } else if prevent_orphans && i == 0 {
                front_1 + leading + front_2
            } else if prevent_widows && i >= 2 && i + 2 == len {
                back_2 + leading + back_1
            } else {
                frame.height()
            };

            // Breaking before the second line leaves an orphan, and breaking
            // before the last one a widow.
            let mut penalty = 0.0;
            if prevent_orphans && i == 1 {
                penalty += costs.orphan().get() * cost::WIDOW_ORPHAN;
            }
            if prevent_widows && i >= 1 && i + 1 == len {
                penalty += costs.widow().get() * cost::WIDOW_ORPHAN;
            }

            self.output
                .push(Child::Line(LineChild { frame, align, need, penalty }));
        }
    }

    /// Collect a block into a [`SingleChild`] or [`MultiChild`] depending on
    /// whether it is breakable.
    fn block(
        &mut self,
        elem: &'a Packed<BlockElem>,
        styles: StyleChain<'a>,
        alone: bool,
    ) {
        let locator = self.locator.next(&elem.span()).local();
        let align = styles.resolve(AlignElem::alignment);
        let sticky = elem.sticky.get(styles);
        let breakable = elem.breakable.get(styles);
        let fr = match elem.height.get(styles) {
            Sizing::Fr(fr) => Some(fr),
            _ => None,
        };

        let fallback = LazyCell::new(|| styles.resolve(ParElem::spacing));
        let spacing = |amount| match amount {
            Smart::Auto => Child::Rel((*fallback).into(), 4),
            Smart::Custom(Spacing::Rel(rel)) => Child::Rel(rel.resolve(styles), 3),
            Smart::Custom(Spacing::Fr(fr)) => Child::Fr(fr, 2),
        };

        self.output.push(spacing(elem.above.get(styles)));

        let below = spacing(elem.below.get(styles));
        let elem = elem.clone();
        let styles = self.relative(styles);
        if !breakable || fr.is_some() {
            self.output.push(Child::Single(Box::new(SingleChild {
                align,
                sticky,
                alone,
                fr,
                elem,
                styles,
                locator,
            })));
        } else {
            self.output.push(Child::Multi(Box::new(MultiChild {
                align,
                sticky,
                alone,
                elem,
                styles,
                locator,
            })));
        }

        self.output.push(below);
        self.par_situation = ParSituation::Other;
    }

    /// Collects a placed element into a [`PlacedChild`].
    fn place(
        &mut self,
        elem: &'a Packed<PlaceElem>,
        styles: StyleChain<'a>,
    ) -> SourceResult<()> {
        let alignment = elem.alignment.get(styles);
        let align_x = alignment.map_or(FixedAlignment::Center, |align| {
            align.x().unwrap_or_default().resolve(styles)
        });
        let align_y = alignment.map(|align| align.y().map(|y| y.resolve(styles)));
        let scope = elem.scope.get(styles);
        let float = elem.float.get(styles);

        match (float, align_y) {
            (true, Smart::Custom(None | Some(FixedAlignment::Center))) => bail!(
                elem.span(),
                "vertical floating placement must be `auto`, `top`, or `bottom`"
            ),
            (false, Smart::Auto) => bail!(
                elem.span(),
                "automatic positioning is only available for floating placement";
                hint: "you can enable floating placement with `place(float: true, ..)`";
            ),
            _ => {}
        }

        if !float && scope == PlacementScope::Parent {
            bail!(
                elem.span(),
                "parent-scoped positioning is currently only available for floating placement";
                hint: "you can enable floating placement with `place(float: true, ..)`";
            );
        }

        let locator = self.locator.next(&elem.span()).local();
        let clearance = elem.clearance.resolve(styles);
        let delta = Axes::new(elem.dx.get(styles), elem.dy.get(styles)).resolve(styles);
        let styles = self.relative(styles);
        self.output.push(Child::Placed(Box::new(PlacedChild {
            align_x,
            align_y,
            scope,
            float,
            clearance,
            delta,
            elem: elem.clone(),
            styles,
            locator,
            alignment,
        })));

        Ok(())
    }

    /// Determines a child's styles relative to the shared ones.
    fn relative(&mut self, styles: StyleChain<'a>) -> Styles {
        match &self.relative {
            Some((last, relative)) if *last == styles => relative.clone(),
            _ => {
                let relative = styles.suffix(self.shared);
                self.relative = Some((styles, relative.clone()));
                relative
            }
        }
    }
}

/// A prepared child in flow layout.
///
/// The larger variants are boxed to keep the enum size down.
#[derive(Debug)]
pub enum Child {
    /// An introspection tag.
    Tag(Tag),
    /// Relative spacing with a specific weakness level.
    Rel(Rel<Abs>, u8),
    /// Fractional spacing with a specific weakness level.
    Fr(Fr, u8),
    /// An already layouted line of a paragraph.
    Line(LineChild),
    /// An unbreakable block.
    Single(Box<SingleChild>),
    /// A breakable block.
    Multi(Box<MultiChild>),
    /// An absolutely or floatingly placed element.
    Placed(Box<PlacedChild>),
    /// A place flush.
    Flush,
    /// An explicit column break.
    Break(bool),
}

/// A child that encapsulates a layouted line of a paragraph.
#[derive(Debug)]
pub struct LineChild {
    pub frame: Frame,
    pub align: Axes<FixedAlignment>,
    pub need: Abs,
    /// The cost of breaking the region before this line, which leaves an
    /// orphan before it or a widow after it.
    pub penalty: f64,
}

/// A child that encapsulates a prepared unbreakable block.
#[derive(Debug)]
pub struct SingleChild {
    pub align: Axes<FixedAlignment>,
    pub sticky: bool,
    pub alone: bool,
    pub fr: Option<Fr>,
    elem: Packed<BlockElem>,
    styles: Styles,
    locator: u128,
}

impl SingleChild {
    /// Build the child's frame given the region's base size.
    pub fn layout(
        &self,
        engine: &mut Engine,
        cx: &FlowCx,
        mut region: Region,
    ) -> SourceResult<Frame> {
        // Vertical expansion is only kept if this block is the only child.
        region.expand.y &= self.alone;
        layout_single_impl(
            engine.world,
            engine.library,
            engine.introspector.into_raw(),
            engine.traced,
            TrackedMut::reborrow_mut(&mut engine.sink),
            engine.route.track(),
            &self.elem,
            cx.locator.with_local(self.locator).track(),
            cx.styles.chain(&self.styles),
            region,
        )
    }
}

/// The cached, internal implementation of [`SingleChild::layout`].
#[comemo::memoize]
#[expect(clippy::too_many_arguments)]
fn layout_single_impl(
    world: Tracked<dyn World + '_>,
    library: &LazyHash<Library>,
    introspector: Tracked<dyn Introspector + '_>,
    traced: Tracked<Traced>,
    sink: TrackedMut<Sink>,
    route: Tracked<Route>,
    elem: &Packed<BlockElem>,
    locator: Tracked<Locator>,
    styles: StyleChain,
    region: Region,
) -> SourceResult<Frame> {
    let introspector = Protected::from_raw(introspector);
    let link = LocatorLink::new(locator);
    let locator = Locator::link(&link);
    let mut engine = Engine {
        library,
        world,
        introspector,
        traced,
        sink,
        route: Route::extend(route),
    };

    layout_and_modify(styles, |styles| {
        layout_single_block(elem, &mut engine, locator, styles, region)
    })
}

/// A child that encapsulates a prepared breakable block.
#[derive(Debug)]
pub struct MultiChild {
    pub align: Axes<FixedAlignment>,
    pub sticky: bool,
    alone: bool,
    elem: Packed<BlockElem>,
    styles: Styles,
    locator: u128,
}

impl MultiChild {
    /// Build the child's frame for one region, continuing from the `state` it
    /// returned for the previous one, if any.
    pub fn layout(
        &self,
        engine: &mut Engine,
        cx: &FlowCx,
        mut regions: Regions,
        state: Option<&BlockState>,
    ) -> SourceResult<BlockStep> {
        // Vertical expansion is only kept if this block is the only child.
        regions.expand.y &= self.alone;
        layout_multi_impl(
            engine.world,
            engine.library,
            engine.introspector.into_raw(),
            engine.traced,
            TrackedMut::reborrow_mut(&mut engine.sink),
            engine.route.track(),
            &self.elem,
            cx.locator.with_local(self.locator).track(),
            cx.styles.chain(&self.styles),
            regions,
            state,
        )
    }
}

/// The cached, internal implementation of [`MultiChild::layout`].
#[comemo::memoize]
#[expect(clippy::too_many_arguments)]
fn layout_multi_impl(
    world: Tracked<dyn World + '_>,
    library: &LazyHash<Library>,
    introspector: Tracked<dyn Introspector + '_>,
    traced: Tracked<Traced>,
    sink: TrackedMut<Sink>,
    route: Tracked<Route>,
    elem: &Packed<BlockElem>,
    locator: Tracked<Locator>,
    styles: StyleChain,
    regions: Regions,
    state: Option<&BlockState>,
) -> SourceResult<BlockStep> {
    let introspector = Protected::from_raw(introspector);
    let link = LocatorLink::new(locator);
    let locator = Locator::link(&link);
    let mut engine = Engine {
        library,
        world,
        introspector,
        traced,
        sink,
        route: Route::extend(route),
    };

    layout_and_modify(styles, |styles| {
        layout_multi_block(elem, &mut engine, locator, styles, regions, state)
    })
}

/// The spilled remains of a `MultiChild` that broke across two regions.
#[derive(Clone, Hash)]
pub struct MultiSpill {
    /// The index of the child.
    pub index: usize,
    /// Where the child continues. This only says how far its layout got, so
    /// that continuing with any regions neither loses nor duplicates content.
    pub state: BlockState,
    /// The footnotes before whose references the child already broke at the
    /// top of a whole region (see [`Cut`](super::compose::Cut)).
    pub cuts: EcoVec<Location>,
}

/// A child that encapsulates a prepared placed element.
#[derive(Debug)]
pub struct PlacedChild {
    pub align_x: FixedAlignment,
    pub align_y: Smart<Option<FixedAlignment>>,
    pub scope: PlacementScope,
    pub float: bool,
    pub clearance: Abs,
    pub delta: Axes<Rel<Abs>>,
    elem: Packed<PlaceElem>,
    styles: Styles,
    locator: u128,
    alignment: Smart<Alignment>,
}

impl PlacedChild {
    /// Build the child's frame given the region's base size.
    pub fn layout(
        &self,
        engine: &mut Engine,
        cx: &FlowCx,
        base: Size,
    ) -> SourceResult<Frame> {
        let align = self.alignment.unwrap_or_else(|| Alignment::CENTER);
        let aligned = AlignElem::alignment.set(align).wrap();
        let styles = cx.styles.chain(&self.styles);
        let styles = styles.chain(&aligned);

        let mut frame = layout_and_modify(styles, |styles| {
            crate::layout_frame(
                engine,
                &self.elem.body,
                cx.locator.with_local(self.locator),
                styles,
                Region::new(base, Axes::splat(false)),
            )
        })?;

        if self.float {
            frame.set_parent(FrameParent::new(
                self.elem.location().unwrap(),
                Inherit::Yes,
            ));
        }

        Ok(frame)
    }

    /// The element's location.
    pub fn location(&self) -> Location {
        self.elem.location().unwrap()
    }
}
