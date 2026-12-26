//! Layout of content into a [`Frame`] or [`Fragment`].

mod block;
mod choice;
mod collect;
mod compose;
mod distribute;

pub(crate) use self::block::unbreakable_pod;

use std::hash::{Hash, Hasher};
use std::num::NonZeroUsize;
use std::ops::Deref;
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};

use comemo::{Track, Tracked, TrackedMut};
use ecow::EcoVec;
use typst_library::diag::{At, SourceResult, bail};
use typst_library::engine::{Engine, Route, Sink, Traced};
use typst_library::foundations::{Content, Packed, Resolve, StyleChain};
use typst_library::introspection::{
    Introspector, Location, LocationKey, Locator, LocatorLink, SplitLocator,
};
use typst_library::layout::{
    Abs, Angle, ColumnsElem, Dir, Em, Fragment, Frame, HAlignment, MultiState, MultiStep,
    PageElem, Region, Regions, Rel, Size, VAlignment,
};
use typst_library::model::{
    ArtifactKind, FootnoteElem, FootnoteEntry, LineNumberingScope, ParLine,
};
use typst_library::routines::{Arenas, FragmentKind, Pair, RealizationKind};
use typst_library::text::TextElem;
use typst_library::visualize::LineElem;
use typst_library::{Library, World};
use typst_utils::{LazyHash, NonZeroExt, Numeric, Protected};

use self::block::{BlockState, BlockStep, layout_multi_block, layout_single_block};
pub(crate) use self::choice::underfull;
use self::choice::{Choice, Outcome, choose, cost};
use self::collect::{
    Child, LineChild, MultiChild, MultiSpill, PlacedChild, SingleChild, collect,
};
use self::compose::FootnoteSpill;

/// Lays out content into a single region, producing a single frame.
pub fn layout_frame(
    engine: &mut Engine,
    content: &Content,
    locator: Locator,
    styles: StyleChain,
    region: Region,
) -> SourceResult<Frame> {
    layout_fragment(engine, content, locator, styles, region.into())
        .map(Fragment::into_frame)
}

/// Lays out content into multiple regions.
///
/// When laying out into just one region, prefer [`layout_frame`].
pub fn layout_fragment(
    engine: &mut Engine,
    content: &Content,
    locator: Locator,
    styles: StyleChain,
    regions: Regions,
) -> SourceResult<Fragment> {
    layout_fragment_impl(
        engine.world,
        engine.library,
        engine.introspector.into_raw(),
        engine.traced,
        TrackedMut::reborrow_mut(&mut engine.sink),
        engine.route.track(),
        content,
        locator.track(),
        styles,
        regions,
    )
}

/// Lays out content one region at a time.
///
/// When called with `state` set to `None` for the first region and to the
/// returned state for each following region, this produces the same frames as
/// [`layout_fragment`] would produce for these regions in one go.
pub fn layout_fragment_step(
    engine: &mut Engine,
    content: &Content,
    locator: Locator,
    styles: StyleChain,
    regions: Regions,
    state: Option<&MultiState>,
) -> SourceResult<MultiStep> {
    let column = ColumnOptions::single();
    layout_step(engine, content, locator, styles, regions, state, column)
}

/// Layout the columns, one region at a time.
///
/// This is different from just laying out into column-sized regions as the
/// columns can interact due to parent-scoped placed elements.
#[typst_macros::time(span = elem.span())]
pub fn layout_columns(
    elem: &Packed<ColumnsElem>,
    engine: &mut Engine,
    locator: Locator,
    styles: StyleChain,
    regions: Regions,
    state: Option<&MultiState>,
) -> SourceResult<MultiStep> {
    let column = ColumnOptions {
        count: elem.count.get(styles),
        balanced: elem.balanced.get(styles),
        gutter: elem.gutter.resolve(styles),
        separator: elem.separator.get_cloned(styles),
    };
    layout_step(engine, &elem.body, locator, styles, regions, state, column)
}

/// The shared implementation of [`layout_fragment_step`] and
/// [`layout_columns`].
fn layout_step(
    engine: &mut Engine,
    content: &Content,
    locator: Locator,
    styles: StyleChain,
    regions: Regions,
    state: Option<&MultiState>,
    column: ColumnOptions,
) -> SourceResult<MultiStep> {
    // Like in `layout_fragment_impl`, this is a layout route segment of its
    // own, so that nested layouts hit the layout depth limit in time.
    let mut engine = Engine {
        library: engine.library,
        world: engine.world,
        introspector: engine.introspector,
        traced: engine.traced,
        sink: TrackedMut::reborrow_mut(&mut engine.sink),
        route: Route::extend(engine.route.track()),
    };
    engine.route.check_layout_depth().at(content.span())?;

    let locator = locator.track();
    let config = configuration(styles, regions, column, FlowMode::Block);
    let mut state = match state {
        Some(state) => state.get::<FlowState>().clone(),
        None => {
            check_expansion(content, regions)?;
            let children = prepare_flow(
                engine.world,
                engine.library,
                engine.introspector.into_raw(),
                engine.traced,
                TrackedMut::reborrow_mut(&mut engine.sink),
                engine.route.track(),
                content,
                locator,
                styles,
                Size::new(config.columns.width, regions.full),
                regions.expand.x,
            )?;
            let work = Work::new(children.len());
            FlowState { children, work }
        }
    };

    let link = LocatorLink::new(locator);
    let locator = Locator::link(&link);
    let cx = FlowCx {
        children: &state.children,
        styles,
        locator: locator.relayout(),
    };
    let (frame, cost) =
        choose(&mut engine, &mut state.work, &cx, &config, locator.relayout(), regions)?;

    let done = state.work.done() && (!regions.expand.y || regions.backlog.is_empty());
    let next = (!done).then(|| MultiState::new(state));
    Ok(MultiStep { frame, next, cost })
}

/// Lays out the regions after the first one of a multi-region layouter, given
/// its `state` after the first one, to look at the frames up to and including
/// the first one for which `stop` returns `true`.
///
/// The side effects are dropped, since the actual layout records them.
pub fn peek_remaining(
    engine: &mut Engine,
    mut regions: Regions,
    mut state: Option<MultiState>,
    mut step: impl FnMut(&mut Engine, Regions, &MultiState) -> SourceResult<MultiStep>,
    mut stop: impl FnMut(&Frame) -> bool,
) -> SourceResult<Vec<Frame>> {
    let (frames, _) = engine.isolate(|engine| {
        let mut frames = vec![];
        while let Some(current) = state.take() {
            regions.next();
            let MultiStep { frame, next, .. } = step(engine, regions, &current)?;
            state = next.filter(|_| !stop(&frame));
            frames.push(frame);
        }
        Ok(frames)
    });
    frames
}

/// The cached, internal implementation of [`layout_fragment`].
#[comemo::memoize]
#[expect(clippy::too_many_arguments)]
fn layout_fragment_impl(
    world: Tracked<dyn World + '_>,
    library: &LazyHash<Library>,
    introspector: Tracked<dyn Introspector + '_>,
    traced: Tracked<Traced>,
    sink: TrackedMut<Sink>,
    route: Tracked<Route>,
    content: &Content,
    locator: Tracked<Locator>,
    styles: StyleChain,
    regions: Regions,
) -> SourceResult<Fragment> {
    check_expansion(content, regions)?;

    let introspector = Protected::from_raw(introspector);
    let link = LocatorLink::new(locator);
    let mut locator = Locator::link(&link).split();
    let mut engine = Engine {
        library,
        world,
        introspector,
        traced,
        sink,
        route: Route::extend(route),
    };

    engine.route.check_layout_depth().at(content.span())?;

    let mut kind = FragmentKind::Block;
    let arenas = Arenas::default();
    let children = (engine.library.routines.realize)(
        RealizationKind::Fragment { kind: &mut kind },
        &mut engine,
        &mut locator,
        &arenas,
        content,
        styles,
    )?;

    layout_flow(
        &mut engine,
        &children,
        &mut locator,
        styles,
        regions,
        ColumnOptions::single(),
        kind.into(),
    )
}

/// Ensures that the regions are finite along the axes content is expanded to.
fn check_expansion(content: &Content, regions: Regions) -> SourceResult<()> {
    if !regions.size.x.is_finite() && regions.expand.x {
        bail!(content.span(), "cannot expand into infinite width");
    }
    if !regions.size.y.is_finite() && regions.expand.y {
        bail!(content.span(), "cannot expand into infinite height");
    }
    Ok(())
}

/// Realizes and collects content, so that it can be laid out one region at a
/// time, with columns of the given base size and horizontal expansion.
#[comemo::memoize]
#[expect(clippy::too_many_arguments)]
fn prepare_flow(
    world: Tracked<dyn World + '_>,
    library: &LazyHash<Library>,
    introspector: Tracked<dyn Introspector + '_>,
    traced: Tracked<Traced>,
    sink: TrackedMut<Sink>,
    route: Tracked<Route>,
    content: &Content,
    locator: Tracked<Locator>,
    styles: StyleChain,
    base: Size,
    expand: bool,
) -> SourceResult<Unique<Vec<Child>>> {
    let introspector = Protected::from_raw(introspector);
    let link = LocatorLink::new(locator);
    let mut locator = Locator::link(&link).split();
    let mut engine = Engine {
        library,
        world,
        introspector,
        traced,
        sink,
        route: Route::extend(route),
    };

    engine.route.check_layout_depth().at(content.span())?;

    let mut kind = FragmentKind::Block;
    let arenas = Arenas::default();
    let children = (engine.library.routines.realize)(
        RealizationKind::Fragment { kind: &mut kind },
        &mut engine,
        &mut locator,
        &arenas,
        content,
        styles,
    )?;

    let children = collect(
        &mut engine,
        &children,
        locator.next(&()),
        styles,
        base,
        expand,
        kind.into(),
    )?;
    Ok(Unique::new(children))
}

/// A shared value that is hashed by a unique ID, since hashing its contents
/// would be much more expensive.
pub(crate) struct Unique<T>(Arc<(u64, T)>);

impl<T> Unique<T> {
    /// Creates a new value that is different from all others.
    pub fn new(value: T) -> Self {
        static NEXT: AtomicU64 = AtomicU64::new(0);
        Self(Arc::new((NEXT.fetch_add(1, Ordering::Relaxed), value)))
    }
}

impl<T> Clone for Unique<T> {
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}

impl<T> Deref for Unique<T> {
    type Target = T;

    fn deref(&self) -> &Self::Target {
        &self.0.1
    }
}

impl<T> Hash for Unique<T> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.0.hash(state);
    }
}

/// Where a flow that is laid out one region at a time continues.
#[derive(Clone, Hash)]
struct FlowState {
    /// The prepared children of the flow.
    children: Unique<Vec<Child>>,
    /// The work that is left to do.
    work: Work,
}

/// The mode a flow can be laid out in.
#[derive(Debug, Copy, Clone, Eq, PartialEq)]
pub enum FlowMode {
    /// A root flow with block-level elements. Like `FlowMode::Block`, but can
    /// additionally host footnotes and line numbers.
    Root,
    /// A flow whose children are block-level elements.
    Block,
    /// A flow whose children are inline-level elements.
    Inline,
}

impl From<FragmentKind> for FlowMode {
    fn from(value: FragmentKind) -> Self {
        match value {
            FragmentKind::Inline => Self::Inline,
            FragmentKind::Block => Self::Block,
        }
    }
}

/// Lays out realized content into regions, potentially with columns.
pub fn layout_flow<'a>(
    engine: &mut Engine,
    children: &[Pair<'a>],
    locator: &mut SplitLocator<'a>,
    shared: StyleChain<'a>,
    mut regions: Regions,
    column: ColumnOptions,
    mode: FlowMode,
) -> SourceResult<Fragment> {
    // Prepare configuration that is shared across the whole flow.
    let config = configuration(shared, regions, column, mode);

    // Collect the elements into pre-processed children. These are much easier
    // to handle than the raw elements.
    let styles = StyleChain::trunk_from_pairs(children).unwrap_or(shared);
    let children_locator = locator.next(&());
    let children = collect(
        engine,
        children,
        children_locator.relayout(),
        styles,
        Size::new(config.columns.width, regions.full),
        regions.expand.x,
        mode,
    )?;

    let cx = FlowCx {
        children: &children,
        styles,
        locator: children_locator,
    };
    let mut work = Work::new(children.len());
    let mut finished = vec![];

    // This loop runs once per region produced by the flow layout.
    loop {
        let (frame, _) =
            choose(engine, &mut work, &cx, &config, locator.next(&()), regions)?;
        finished.push(frame);

        // Terminate the loop when everything is processed, though draining the
        // backlog if necessary.
        if work.done() && (!regions.expand.y || regions.backlog.is_empty()) {
            break;
        }

        regions.next();
    }

    Ok(Fragment::frames(finished))
}

/// Determine the flow's configuration.
fn configuration<'x>(
    shared: StyleChain<'x>,
    regions: Regions,
    column: ColumnOptions,
    mode: FlowMode,
) -> Config<'x> {
    Config {
        mode,
        shared,
        columns: {
            let mut count = column.count.get();
            if !regions.size.x.is_finite() {
                count = 1;
            }

            let gutter = column.gutter.relative_to(regions.base().x);
            let width = (regions.size.x - gutter * (count - 1) as f64) / count as f64;
            let dir = shared.resolve(TextElem::dir);
            ColumnConfig {
                count,
                width,
                gutter,
                dir,
                balanced: column.balanced,
                separator: column.separator.map(|separator| {
                    separator
                        .set(LineElem::length, Rel::one())
                        .set(LineElem::angle, Angle::deg(90.0))
                        .aligned(HAlignment::Center + VAlignment::Horizon)
                }),
            }
        },
        footnote: FootnoteConfig {
            separator: shared
                .get_cloned(FootnoteEntry::separator)
                .artifact(ArtifactKind::Other),
            clearance: shared.resolve(FootnoteEntry::clearance),
            gap: shared.resolve(FootnoteEntry::gap),
            expand: regions.expand.x,
        },
        line_numbers: (mode == FlowMode::Root).then(|| LineNumberConfig {
            scope: shared.get(ParLine::numbering_scope),
            default_clearance: {
                let width = if shared.get(PageElem::flipped) {
                    shared.resolve(PageElem::height)
                } else {
                    shared.resolve(PageElem::width)
                };

                // Clamp below is safe (min <= max): if the font size is
                // negative, we set min = max = 0; otherwise,
                // `0.75 * size <= 2.5 * size` for zero and positive sizes.
                (0.026 * width.unwrap_or_default()).clamp(
                    Em::new(0.75).resolve(shared).max(Abs::zero()),
                    Em::new(2.5).resolve(shared).max(Abs::zero()),
                )
            },
        }),
    }
}

/// The children of a flow and what is needed to lay them out.
struct FlowCx<'a> {
    /// The prepared children.
    children: &'a [Child],
    /// The styles that the styles of the children are relative to.
    styles: StyleChain<'a>,
    /// A locator with the same link as the locators of the children, which
    /// are stored by their local hash.
    locator: Locator<'a>,
}

/// The work that is left to do by flow layout.
///
/// Refers to the children by their index, so that it doesn't borrow them.
#[derive(Clone, Hash)]
struct Work {
    /// The index of the first child that we haven't processed yet.
    cursor: usize,
    /// The number of children.
    len: usize,
    /// Leftovers from a breakable block.
    spill: Option<MultiSpill>,
    /// Queued floats that didn't fit in previous regions.
    floats: EcoVec<usize>,
    /// Queued footnotes that didn't fit in previous regions.
    footnotes: EcoVec<Packed<FootnoteElem>>,
    /// A footnote entry that didn't fully fit. Similar to `spill`.
    footnote_spill: Option<FootnoteSpill>,
    /// Queued tags that will be attached to the next frame.
    tags: EcoVec<usize>,
    /// Identifies floats and footnotes that can be skipped if visited because
    /// they were already handled and incorporated as column or page level
    /// insertions. This is sorted.
    skips: EcoVec<LocationKey>,
}

impl Work {
    /// Create the initial work state for the given number of children.
    fn new(len: usize) -> Self {
        Self {
            cursor: 0,
            len,
            spill: None,
            floats: EcoVec::new(),
            footnotes: EcoVec::new(),
            footnote_spill: None,
            tags: EcoVec::new(),
            skips: EcoVec::new(),
        }
    }

    /// Get the index of the first unprocessed child.
    fn head(&self) -> Option<usize> {
        (self.cursor < self.len).then_some(self.cursor)
    }

    /// Mark the `head()` child as processed.
    fn advance(&mut self) {
        self.cursor += 1;
    }

    /// Whether all work is done. This means we can terminate flow layout.
    fn done(&self) -> bool {
        self.cursor == self.len
            && self.spill.is_none()
            && self.floats.is_empty()
            && self.footnote_spill.is_none()
            && self.footnotes.is_empty()
    }

    /// Add skipped floats and footnotes from the insertion areas to the skip
    /// set.
    fn extend_skips(&mut self, skips: &[Location]) {
        for &loc in skips {
            let key = LocationKey::new(loc);
            if let Err(i) = self.skips.binary_search(&key) {
                self.skips.insert(i, key);
            }
        }
    }
}

/// Options defining the column layout.
#[derive(Hash)]
pub struct ColumnOptions {
    /// The number of columns.
    pub count: NonZeroUsize,
    /// Whether column heights are to be equalized.
    pub balanced: bool,
    /// The spacing between columns.
    pub gutter: Rel<Abs>,
    /// The separator between columns.
    pub separator: Option<Content>,
}

impl ColumnOptions {
    /// Options for a single column.
    fn single() -> Self {
        Self {
            count: NonZeroUsize::ONE,
            balanced: false,
            gutter: Rel::zero(),
            separator: None,
        }
    }
}

/// Shared configuration for the whole flow.
struct Config<'x> {
    /// Whether this is the root flow, which can host footnotes and line
    /// numbers.
    mode: FlowMode,
    /// The styles shared by the whole flow. This is used for footnotes and line
    /// numbers.
    shared: StyleChain<'x>,
    /// Settings for columns.
    columns: ColumnConfig,
    /// Settings for footnotes.
    footnote: FootnoteConfig,
    /// Settings for line numbers.
    line_numbers: Option<LineNumberConfig>,
}

/// Configuration of footnotes.
struct FootnoteConfig {
    /// The separator between flow content and footnotes. Typically a line.
    separator: Content,
    /// The amount of space left above the separator.
    clearance: Abs,
    /// The gap between footnote entries.
    gap: Abs,
    /// Whether horizontal expansion is enabled for footnotes.
    expand: bool,
}

/// Configuration of columns.
struct ColumnConfig {
    /// The number of columns.
    count: usize,
    /// The width of each column.
    width: Abs,
    /// The amount of space between columns.
    gutter: Abs,
    /// The horizontal direction in which columns progress. Defined by
    /// `text.dir`.
    dir: Dir,
    /// Whether to equalize the height of columns by breaking columns early.
    balanced: bool,
    /// The separator between columns.
    separator: Option<Content>,
}

/// Configuration of line numbers.
struct LineNumberConfig {
    /// Where line numbers are reset.
    scope: LineNumberingScope,
    /// The default clearance for `auto`.
    ///
    /// This value should be relative to the page's width, such that the
    /// clearance between line numbers and text is small when the page is,
    /// itself, small. However, that could cause the clearance to be too small
    /// or too large when considering the current text size; in particular, a
    /// larger text size would require more clearance to be able to tell line
    /// numbers apart from text, whereas a smaller text size requires less
    /// clearance so they aren't way too far apart. Therefore, the default
    /// value is a percentage of the page width clamped between `0.75em` and
    /// `2.5em`.
    default_clearance: Abs,
}
