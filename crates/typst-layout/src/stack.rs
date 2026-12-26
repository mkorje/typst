use std::ops::ControlFlow;

use typst_library::diag::{SourceResult, bail};
use typst_library::engine::Engine;
use typst_library::foundations::{Content, Packed, Resolve, StyleChain, StyledElem};
use typst_library::introspection::{Locator, SplitLocator};
use typst_library::layout::{
    Abs, AlignElem, Axes, Axis, BreakCost, Dir, FixedAlignment, Fr, Frame, HElem,
    MultiState, MultiStep, Point, Regions, Size, Spacing, StackChild, StackElem, VElem,
};
use typst_syntax::Span;
use typst_utils::{Get, Numeric};

/// Layout the stack, one region at a time.
#[typst_macros::time(span = elem.span())]
pub fn layout_stack(
    elem: &Packed<StackElem>,
    engine: &mut Engine,
    locator: Locator,
    styles: StyleChain,
    regions: Regions,
    state: Option<&MultiState>,
) -> SourceResult<MultiStep> {
    type Layouter = fn(
        &mut Engine,
        StyleChain,
        Regions,
        Option<&MultiState>,
    ) -> SourceResult<MultiStep>;
    layout_stack_internal::<Layouter>(
        elem.children.iter().map(From::from),
        elem.span(),
        elem.spacing.get(styles),
        elem.dir.get(styles),
        engine,
        locator,
        styles,
        regions,
        state,
    )
}

/// Similar to a [`StackChild`], but with an additional variant that allows
/// specifying a custom layouter for a child. Useful when using stack layout to
/// create other layouters, such as that of lists.
pub enum StackLayoutChild<'a, F>
where
    F: Fn(
        &mut Engine,
        StyleChain,
        Regions,
        Option<&MultiState>,
    ) -> SourceResult<MultiStep>,
{
    /// A stack child with content or spacing.
    StackChild(&'a StackChild),
    /// A child with a custom layouter, producing its own frames one region at a
    /// time.
    CustomLayouter(F),
}

impl<'a, F> From<&'a StackChild> for StackLayoutChild<'a, F>
where
    F: Fn(
        &mut Engine,
        StyleChain,
        Regions,
        Option<&MultiState>,
    ) -> SourceResult<MultiStep>,
{
    fn from(value: &'a StackChild) -> Self {
        Self::StackChild(value)
    }
}

/// Where a stack continues after a region.
#[derive(Hash)]
struct StackState {
    /// The index of the child to continue with.
    child: usize,
    /// Where the child continues, if it was already started.
    inner: Option<MultiState>,
}

/// Layout multiple cells like a stack. Requires only the spacing to insert
/// between blocks, the stack growth direction, its children, as well as
/// relevant layout information.
///
/// In particular, this doesn't require creating a stack element explicitly, as
/// it requires `Content`, which has restrictions as to which values it can
/// hold. In particular, elements, even if internal, cannot contain
/// borrows/lifetime generics, even though they can have custom layout
/// procedures. Therefore, calling this function allows customizing stack layout
/// more deeply, such as for lists, which need a custom layout function that
/// might borrow data from the environment for each list item (a stack child).
/// Each child receives relevant layout data from the stack as well.
///
/// Like multi-region layouters, this lays out one region at a time.
#[expect(clippy::too_many_arguments)]
pub fn layout_stack_internal<'a, F>(
    children: impl IntoIterator<Item = StackLayoutChild<'a, F>>,
    span: Span,
    spacing: Option<Spacing>,
    dir: Dir,
    engine: &mut Engine,
    locator: Locator,
    styles: StyleChain,
    regions: Regions,
    state: Option<&MultiState>,
) -> SourceResult<MultiStep>
where
    F: Fn(
        &mut Engine,
        StyleChain,
        Regions,
        Option<&MultiState>,
    ) -> SourceResult<MultiStep>,
{
    let mut layouter = StackLayouter::new(span, dir, locator, styles, regions);
    let axis = layouter.dir.axis();
    let mut deferred = None;

    let state = state.map(MultiState::get::<StackState>);
    let start = state.map_or(0, |state| state.child);
    let mut inner = state.and_then(|state| state.inner.as_ref());

    for (i, child) in children.into_iter().enumerate() {
        // Children that ended in previous regions still use up a locator.
        if i < start {
            if let StackLayoutChild::StackChild(StackChild::Block(block)) = child
                && transparent_spacing(block, axis).is_none()
            {
                layouter.locator.next(&block.span());
            }
            continue;
        }

        let flow = match child {
            StackLayoutChild::StackChild(StackChild::Spacing(kind)) => {
                layouter.layout_spacing(*kind);
                deferred = None;
                continue;
            }
            StackLayoutChild::StackChild(StackChild::Block(block)) => {
                if let Some(amount) = transparent_spacing(block, axis) {
                    layouter.layout_spacing(amount);
                    deferred = None;
                    continue;
                }

                if let Some(kind) = deferred {
                    layouter.layout_spacing(kind);
                }

                layouter.layout_block(engine, block, styles, inner.take())?
            }
            StackLayoutChild::CustomLayouter(custom_layouter) => {
                if let Some(kind) = deferred {
                    layouter.layout_spacing(kind);
                }

                layouter.layout_custom_layouter(
                    engine,
                    custom_layouter,
                    styles,
                    inner.take(),
                )?
            }
        };

        if let ControlFlow::Break(inner) = flow {
            return layouter
                .finish(Some(MultiState::new(StackState { child: i, inner })));
        }

        deferred = spacing;
    }

    layouter.finish(None)
}

/// Transparently handles `h` and `v` along the stack's axis.
fn transparent_spacing(block: &Content, axis: Axis) -> Option<Spacing> {
    match axis {
        Axis::X => block.to_packed::<HElem>().map(|h| h.amount),
        Axis::Y => block.to_packed::<VElem>().map(|v| v.amount),
    }
}

/// Performs stack layout for one region.
struct StackLayouter<'a> {
    /// The span to raise errors at during layout.
    span: Span,
    /// The stacking direction.
    dir: Dir,
    /// The axis of the stacking direction.
    axis: Axis,
    /// Provides unique locations to the stack's children.
    locator: SplitLocator<'a>,
    /// The inherited styles.
    styles: StyleChain<'a>,
    /// The regions to layout children into.
    regions: Regions<'a>,
    /// Whether the stack itself should expand to fill the region.
    expand: Axes<bool>,
    /// The initial size of the current region before we started subtracting.
    initial: Size,
    /// The generic size used by the frames for the current region.
    used: GenericSize<Abs>,
    /// The sum of fractions in the current region.
    fr: Fr,
    /// Already layouted items whose exact positions are not yet known due to
    /// fractional spacing.
    items: Vec<StackItem>,
    /// What the breaks in the region cost.
    cost: BreakCost,
}

/// A prepared item in a stack layout.
enum StackItem {
    /// Absolute spacing between other items.
    Absolute(Abs),
    /// Fractional spacing between other items.
    Fractional(Fr),
    /// A frame for a layouted block.
    Frame(Frame, Axes<FixedAlignment>),
}

impl<'a> StackLayouter<'a> {
    /// Create a new stack layouter.
    fn new(
        span: Span,
        dir: Dir,
        locator: Locator<'a>,
        styles: StyleChain<'a>,
        mut regions: Regions<'a>,
    ) -> Self {
        let axis = dir.axis();
        let expand = regions.expand;

        // Disable expansion along the block axis for children.
        regions.expand.set(axis, false);

        Self {
            span,
            dir,
            axis,
            locator: locator.split(),
            styles,
            regions,
            expand,
            initial: regions.size,
            used: GenericSize::zero(),
            fr: Fr::zero(),
            items: vec![],
            cost: BreakCost::default(),
        }
    }

    /// Add spacing along the spacing direction.
    fn layout_spacing(&mut self, spacing: Spacing) {
        match spacing {
            Spacing::Rel(v) => {
                // Resolve the spacing and limit it to the remaining space.
                let resolved = v
                    .resolve(self.styles)
                    .relative_to(self.regions.base().get(self.axis));
                let remaining = self.regions.size.get_mut(self.axis);
                let limited = resolved.min(*remaining);
                if self.dir.axis() == Axis::Y {
                    *remaining -= limited;
                }
                self.used.main += limited;
                self.items.push(StackItem::Absolute(resolved));
            }
            Spacing::Fr(v) => {
                self.fr += v;
                self.items.push(StackItem::Fractional(v));
            }
        }
    }

    /// Layout an arbitrary block, continuing from the given state. If it
    /// continues in the next region, breaks with where it does, which is `None`
    /// if it wasn't started yet.
    fn layout_block(
        &mut self,
        engine: &mut Engine,
        block: &Content,
        styles: StyleChain,
        state: Option<&MultiState>,
    ) -> SourceResult<ControlFlow<Option<MultiState>>> {
        if state.is_none() && self.regions.is_full() {
            return Ok(ControlFlow::Break(None));
        }

        // Block-axis alignment of the `AlignElem` is respected by stacks.
        let align = if let Some(align) = block.to_packed::<AlignElem>() {
            align.alignment.get(styles)
        } else if let Some(styled) = block.to_packed::<StyledElem>() {
            styles.chain(&styled.styles).get(AlignElem::alignment)
        } else {
            styles.get(AlignElem::alignment)
        }
        .resolve(styles);

        let step = crate::layout_fragment_step(
            engine,
            block,
            self.locator.next(&block.span()),
            styles,
            self.regions,
            state,
        )?;

        Ok(self.layout_step(align, step))
    }

    /// Layout a child with a custom layouter procedure. See
    /// [`Self::layout_block`].
    fn layout_custom_layouter(
        &mut self,
        engine: &mut Engine,
        layouter: impl Fn(
            &mut Engine,
            StyleChain,
            Regions,
            Option<&MultiState>,
        ) -> SourceResult<MultiStep>,
        styles: StyleChain,
        state: Option<&MultiState>,
    ) -> SourceResult<ControlFlow<Option<MultiState>>> {
        if state.is_none() && self.regions.is_full() {
            return Ok(ControlFlow::Break(None));
        }

        let align = styles.get(AlignElem::alignment).resolve(styles);

        let step = layouter(engine, styles, self.regions, state)?;

        Ok(self.layout_step(align, step))
    }

    /// Store laid out content, coming from either a block or a custom layouter.
    fn layout_step(
        &mut self,
        align: Axes<FixedAlignment>,
        step: MultiStep,
    ) -> ControlFlow<Option<MultiState>> {
        // Grow our size, shrink the region and save the frame for later.
        let specific_size = step.frame.size();
        if self.dir.axis() == Axis::Y {
            self.regions.size.y -= specific_size.y;
        }

        let generic_size = match self.axis {
            Axis::X => GenericSize::new(specific_size.y, specific_size.x),
            Axis::Y => GenericSize::new(specific_size.x, specific_size.y),
        };

        self.used.main += generic_size.main;
        self.used.cross.set_max(generic_size.cross);

        self.items.push(StackItem::Frame(step.frame, align));
        self.cost += step.cost;

        match step.next {
            Some(next) => ControlFlow::Break(Some(next)),
            None => ControlFlow::Continue(()),
        }
    }

    /// Finish the region and return its frame alongside where the stack
    /// continues.
    fn finish(mut self, next: Option<MultiState>) -> SourceResult<MultiStep> {
        // Determine the size of the stack in this region depending on whether
        // the region expands.
        let mut size = self
            .expand
            .select(self.initial, self.used.into_axes(self.axis))
            .min(self.initial);

        // Expand fully if there are fr spacings.
        let full = self.initial.get(self.axis);
        let remaining = full - self.used.main;
        if !self.fr.is_zero() && full.is_finite() {
            self.used.main = full;
            size.set(self.axis, full);
        }

        if !size.is_finite() {
            bail!(self.span, "stack spacing is infinite");
        }

        let mut output = Frame::soft(size);
        let mut cursor = Abs::zero();
        let mut ruler: FixedAlignment = self.dir.start().into();

        // Place all frames.
        for item in self.items.drain(..) {
            match item {
                StackItem::Absolute(v) => cursor += v,
                StackItem::Fractional(v) => cursor += v.share(self.fr, remaining),
                StackItem::Frame(frame, align) => {
                    if self.dir.is_positive() {
                        ruler = ruler.max(align.get(self.axis));
                    } else {
                        ruler = ruler.min(align.get(self.axis));
                    }

                    // Align along the main axis.
                    let parent = size.get(self.axis);
                    let child = frame.size().get(self.axis);
                    let main = ruler.position(parent - self.used.main)
                        + if self.dir.is_positive() {
                            cursor
                        } else {
                            self.used.main - child - cursor
                        };

                    // Align along the cross axis.
                    let other = self.axis.other();
                    let cross = align
                        .get(other)
                        .position(size.get(other) - frame.size().get(other));

                    let pos = GenericSize::new(cross, main).to_point(self.axis);
                    cursor += child;
                    output.push_frame(pos, frame);
                }
            }
        }

        Ok(MultiStep { frame: output, next, cost: self.cost })
    }
}

/// A generic size with main and cross axes. The axes are generic, meaning the
/// main axis could correspond to either the X or the Y axis.
#[derive(Default, Copy, Clone, Eq, PartialEq, Hash)]
struct GenericSize<T> {
    /// The cross component, along the axis perpendicular to the main.
    pub cross: T,
    /// The main component.
    pub main: T,
}

impl<T> GenericSize<T> {
    /// Create a new instance from the two components.
    const fn new(cross: T, main: T) -> Self {
        Self { cross, main }
    }

    /// Convert to the specific representation, given the current main axis.
    fn into_axes(self, main: Axis) -> Axes<T> {
        match main {
            Axis::X => Axes::new(self.main, self.cross),
            Axis::Y => Axes::new(self.cross, self.main),
        }
    }
}

impl GenericSize<Abs> {
    /// The zero value.
    fn zero() -> Self {
        Self { cross: Abs::zero(), main: Abs::zero() }
    }

    /// Convert to a point.
    fn to_point(self, main: Axis) -> Point {
        self.into_axes(main).to_point()
    }
}
