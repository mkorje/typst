use std::cell::LazyCell;

use smallvec::SmallVec;
use typst_library::diag::SourceResult;
use typst_library::engine::Engine;
use typst_library::foundations::{Packed, Resolve, StyleChain};
use typst_library::introspection::Locator;
use typst_library::layout::{
    Abs, Axes, BlockBody, BlockElem, BreakCost, Frame, FrameKind, MultiState, MultiStep,
    Region, Regions, Rel, Sides, Size, Sizing,
};
use typst_library::visualize::Stroke;
use typst_utils::Numeric;

use crate::modifiers::{FrameModifiers, FrameModify};
use crate::shapes::{clip_rect, fill_and_stroke};

/// Lay this out as an unbreakable block.
#[typst_macros::time(name = "block", span = elem.span())]
pub fn layout_single_block(
    elem: &Packed<BlockElem>,
    engine: &mut Engine,
    locator: Locator,
    styles: StyleChain,
    region: Region,
) -> SourceResult<Frame> {
    // Fetch sizing properties.
    let width = elem.width.get(styles);
    let height = elem.height.get(styles);
    let inset = elem.inset.resolve(styles).unwrap_or_default();

    // Build the pod regions.
    let pod = unbreakable_pod(&width.into(), &height, &inset, styles, region.size);

    // Layout the body.
    let body = elem.body.get_ref(styles);
    let mut frame = match body {
        // If we have no body, just create one frame. Its size will be
        // adjusted below.
        None => Frame::hard(Size::zero()),

        // If we have content as our body, just layout it.
        Some(BlockBody::Content(body)) => {
            crate::layout_frame(engine, body, locator.relayout(), styles, pod)?
        }

        // If we have a child that wants to layout with just access to the
        // base region, give it that.
        Some(BlockBody::SingleLayouter(callback)) => {
            callback.call(engine, locator, styles, pod)?
        }

        // If we have a child that wants to layout with full region access,
        // we layout it.
        Some(BlockBody::MultiLayouter(callback)) => {
            let expand = (pod.expand | region.expand) & pod.size.map(Abs::is_finite);
            let pod = Region { expand, ..pod };
            callback.call(engine, locator, styles, pod.into(), None)?.frame
        }
    };

    // Explicit blocks are boundaries for gradient relativeness.
    if matches!(body, None | Some(BlockBody::Content(_))) {
        frame.set_kind(FrameKind::Hard);
    }

    // Enforce a correct frame size on the expanded axes. Do this before
    // applying the inset, since the pod shrunk.
    frame.set_size(pod.expand.select(pod.size, frame.size()));

    // Apply the inset.
    if !inset.is_zero() {
        crate::pad::grow(&mut frame, &inset);
    }

    // Prepare fill and stroke.
    let fill = elem.fill.get_cloned(styles);
    let stroke = elem
        .stroke
        .resolve(styles)
        .unwrap_or_default()
        .map(|s| s.map(Stroke::unwrap_or_default));

    // Only fetch these if necessary (for clipping or filling/stroking).
    let outset = LazyCell::new(|| elem.outset.resolve(styles).unwrap_or_default());
    let radius = LazyCell::new(|| elem.radius.resolve(styles).unwrap_or_default());

    // Clip the contents, if requested.
    if elem.clip.get(styles) {
        frame.clip(clip_rect(frame.size(), &radius, &stroke, &outset));
    }

    // Add fill and/or stroke.
    if fill.is_some() || stroke.iter().any(Option::is_some) {
        fill_and_stroke(&mut frame, fill, &stroke, &outset, &radius, elem.span());
    }

    // Assign label to each frame in the fragment.
    if let Some(label) = elem.label() {
        frame.label(label);
    }

    Ok(frame)
}

/// Lay this out as a breakable block, one region at a time.
///
/// The `regions` contain the current region followed by predictions of the
/// upcoming ones. The `state` is the one returned for the previous region.
#[typst_macros::time(name = "block", span = elem.span())]
pub fn layout_multi_block(
    elem: &Packed<BlockElem>,
    engine: &mut Engine,
    locator: Locator,
    styles: StyleChain,
    regions: Regions,
    state: Option<&BlockState>,
) -> SourceResult<BlockStep> {
    // Fetch sizing properties.
    let width = elem.width.get(styles);
    let height = elem.height.get(styles);
    let inset = elem.inset.resolve(styles).unwrap_or_default();

    // Allocate a small vector for backlogs.
    let mut buf = SmallVec::<[Abs; 2]>::new();

    // Resolve a fixed height to a concrete size, or take what remains of it
    // after the previous regions.
    let fixed = match (state, height) {
        (Some(state), _) => state.fixed,
        (None, Sizing::Rel(rel)) => {
            Some(rel.resolve(styles).relative_to(regions.base().y))
        }
        (None, _) => None,
    };

    // Build the pod regions.
    let height = fixed.map_or(height, |fixed| Sizing::Rel(fixed.into()));
    let mut pod =
        breakable_pod(&width.into(), &height, &inset, styles, regions, &mut buf);

    // The base height of all regions after the first is their own height.
    if state.is_some() {
        pod.full = pod.size.y;
    }

    // Lays out one region of the body.
    let body = elem.body.get_ref(styles);
    let step = |engine: &mut Engine, pod: Regions, state: Option<&MultiState>| match body
    {
        // If we have no body, just create one frame plus one per backlog
        // region. We create them zero-sized; if necessary, their size will
        // be adjusted below.
        None => {
            let more = pod.expand.y && !pod.backlog.is_empty();
            let next = more.then(|| MultiState::new(()));
            Ok(MultiStep::new(Frame::hard(Size::zero()), next))
        }

        // If we have content as our body, just layout it.
        Some(BlockBody::Content(body)) => {
            let locator = locator.relayout();
            crate::layout_fragment_step(engine, body, locator, styles, pod, state)
        }

        // If we have a child that wants to layout with just access to the
        // base region, give it that.
        Some(BlockBody::SingleLayouter(callback)) => {
            let pod = Region::new(pod.base(), pod.expand);
            let frame = callback.call(engine, locator.relayout(), styles, pod)?;
            Ok(MultiStep::new(frame, None))
        }

        // If we have a child that wants to layout with full region access,
        // we layout it.
        //
        // For auto-sized multi-layouters, we propagate the outer expansion
        // so that they can decide for themselves. We also ensure again to
        // only expand if the size is finite.
        Some(BlockBody::MultiLayouter(callback)) => {
            let expand = (pod.expand | regions.expand) & pod.size.map(Abs::is_finite);
            let pod = Regions { expand, ..pod };
            callback.call(engine, locator.relayout(), styles, pod, state)
        }
    };

    // Layout the body.
    let mut consistent_width = state.and_then(|state| state.width);
    if let Some(width) = consistent_width {
        pod.size.x = width;
        pod.expand.x = true;
    }
    let (mut result, mut sink) =
        engine.isolate(|engine| step(engine, pod, state.map(|state| &state.body)));

    // If the body is automatically sized and continues in another region, its
    // width must be consistent across all regions: that of its widest content,
    // which we measure in a region of infinite height. If the frame has another
    // width, we need to relayout with expansion.
    if state.is_none()
        && !pod.expand.x
        && matches!(body, Some(BlockBody::Content(_)))
        && let Ok(MultiStep { frame, next: Some(_), .. }) = &result
    {
        let infinite = Region::new(Size::new(pod.size.x, Abs::inf()), Axes::splat(false));
        let infinite = Regions { full: pod.full, ..infinite.into() };
        let (measured, _) = engine.isolate(|engine| step(engine, infinite, None));
        let width = measured?.frame.width();
        let relayout = !width.approx_eq(frame.width());
        consistent_width = Some(width);
        pod.size.x = width;
        pod.expand.x = true;
        if relayout {
            (result, sink) = engine.isolate(|engine| step(engine, pod, None));
        }
    }

    let MultiStep { mut frame, next, cost } = result?;
    engine.commit(sink);

    // Prepare fill and stroke.
    let fill = elem.fill.get_cloned(styles);
    let stroke = elem
        .stroke
        .resolve(styles)
        .unwrap_or_default()
        .map(|s| s.map(Stroke::unwrap_or_default));

    // Only fetch these if necessary (for clipping or filling/stroking).
    let outset = LazyCell::new(|| elem.outset.resolve(styles).unwrap_or_default());
    let radius = LazyCell::new(|| elem.radius.resolve(styles).unwrap_or_default());

    // Skip filling, stroking and labeling the first frame if it is empty and
    // a non-empty one follows.
    let empty = frame.is_empty();
    let vacant = empty && fixed.is_none() && frame.height().approx_empty();
    let orphan = empty
        && state.is_none()
        && crate::flow::peek_remaining(
            engine,
            pod,
            next.clone(),
            |engine, pod, state| step(engine, pod, Some(state)),
            |frame| !frame.is_empty(),
        )?
        .iter()
        .any(|frame| !frame.is_empty());

    // Explicit blocks are boundaries for gradient relativeness.
    if matches!(body, None | Some(BlockBody::Content(_))) {
        frame.set_kind(FrameKind::Hard);
    }

    // Enforce a correct frame size on the expanded axes. Do this before
    // applying the inset, since the pod shrunk.
    frame.set_size(pod.expand.select(pod.size, frame.size()));

    // Apply the inset.
    if !inset.is_zero() {
        crate::pad::grow(&mut frame, &inset);
    }

    // Clip the contents, if requested.
    if elem.clip.get(styles) {
        frame.clip(clip_rect(frame.size(), &radius, &stroke, &outset));
    }

    // Add fill and/or stroke.
    if !orphan && (fill.is_some() || stroke.iter().any(Option::is_some)) {
        fill_and_stroke(&mut frame, fill, &stroke, &outset, &radius, elem.span());
    }

    // Assign label to each frame. Skip an empty orphan frame, as a label would
    // make it non-empty.
    if let Some(label) = elem.label()
        && !orphan
    {
        frame.label(label);
    }

    let next = next.map(|body| BlockState {
        body,
        fixed: fixed.map(|fixed| fixed - buf[0]),
        width: consistent_width,
    });

    Ok(BlockStep { frame, cost, next, orphan, empty, vacant })
}

/// Where a breakable block continues.
#[derive(Clone, Hash)]
pub struct BlockState {
    /// Where the body continues.
    body: MultiState,
    /// What remains of the block's fixed height, if it has one.
    fixed: Option<Abs>,
    /// The width that the body's frames have, if it must be consistent.
    width: Option<Abs>,
}

/// The result of laying out one region of a breakable block.
#[derive(Clone)]
pub struct BlockStep {
    /// The frame for the region.
    pub frame: Frame,
    /// What the breaks in the frame cost.
    pub cost: BreakCost,
    /// Where the block continues, if it does.
    pub next: Option<BlockState>,
    /// Whether this is the first frame and holds nothing of the body, although
    /// a later one does.
    pub orphan: bool,
    /// Whether the frame holds nothing of the body, but at most the block's
    /// own decoration.
    pub empty: bool,
    /// Whether, on top of that, nothing in the frame takes up space, like
    /// spacing or a fixed height do.
    pub vacant: bool,
}

impl FrameModify for BlockStep {
    fn modify(&mut self, modifiers: &FrameModifiers) {
        self.frame.modify(modifiers);
    }
}

/// Builds the pod region for an unbreakable sized container.
pub(crate) fn unbreakable_pod(
    width: &Sizing,
    height: &Sizing,
    inset: &Sides<Rel<Abs>>,
    styles: StyleChain,
    base: Size,
) -> Region {
    // Resolve the size.
    let mut size = Size::new(
        match width {
            // - For auto, the whole region is available.
            // - Fr is handled outside and already factored into the `region`,
            //   so we can treat it equivalently to 100%.
            Sizing::Auto | Sizing::Fr(_) => base.x,
            // Resolve the relative sizing.
            Sizing::Rel(rel) => rel.resolve(styles).relative_to(base.x),
        },
        match height {
            Sizing::Auto | Sizing::Fr(_) => base.y,
            Sizing::Rel(rel) => rel.resolve(styles).relative_to(base.y),
        },
    );

    // Take the inset, if any, into account.
    if !inset.is_zero() {
        size = crate::pad::shrink(size, inset);
    }

    // If the child is manually, the size is forced and we should enable
    // expansion.
    let expand = Axes::new(
        *width != Sizing::Auto && size.x.is_finite(),
        *height != Sizing::Auto && size.y.is_finite(),
    );

    Region::new(size, expand)
}

/// Builds the pod regions for a breakable sized container.
fn breakable_pod<'a>(
    width: &Sizing,
    height: &Sizing,
    inset: &Sides<Rel<Abs>>,
    styles: StyleChain,
    regions: Regions,
    buf: &'a mut SmallVec<[Abs; 2]>,
) -> Regions<'a> {
    let base = regions.base();

    // The vertical region sizes we're about to build.
    let first;
    let full;
    let backlog: &mut [Abs];
    let last;

    // If the block has a fixed height, things are very different, so we
    // handle that case completely separately.
    match height {
        Sizing::Auto | Sizing::Fr(_) => {
            // If the block is automatically sized, we can just inherit the
            // regions.
            first = regions.size.y;
            full = regions.full;
            buf.extend_from_slice(regions.backlog);
            backlog = buf;
            last = regions.last;
        }

        Sizing::Rel(rel) => {
            // Resolve the sizing to a concrete size.
            let resolved = rel.resolve(styles).relative_to(base.y);

            // Since we're manually sized, the resolved size is the base height.
            full = resolved;

            // Distribute the fixed height across a start region and a backlog.
            (first, backlog) = distribute(resolved, regions, buf);

            // If the height is manually sized, we don't want a final repeatable
            // region.
            last = None;
        }
    }

    // Resolve the horizontal sizing to a concrete width and combine
    // `width` and `first` into `size`.
    let mut size = Size::new(
        match width {
            Sizing::Auto | Sizing::Fr(_) => regions.size.x,
            Sizing::Rel(rel) => rel.resolve(styles).relative_to(base.x),
        },
        first,
    );

    // Take the inset, if any, into account, applying it to the
    // individual region components.
    let (mut full, mut last) = (full, last);
    if !inset.is_zero() {
        crate::pad::shrink_multiple(&mut size, &mut full, backlog, &mut last, inset);
    }

    // If the child is manually, the size is forced and we should enable
    // expansion.
    let expand = Axes::new(
        *width != Sizing::Auto && size.x.is_finite(),
        *height != Sizing::Auto && size.y.is_finite(),
    );

    Regions { size, full, backlog, last, expand }
}

/// Distribute a fixed height spread over existing regions into a new first
/// height and a new backlog.
///
/// Note that, if the given height fits within the first region, no backlog is
/// generated and the first region's height shrinks to fit exactly the given
/// height. In particular, negative and zero heights always fit in any region,
/// so such heights are always directly returned as the new first region
/// height.
fn distribute<'a>(
    height: Abs,
    mut regions: Regions,
    buf: &'a mut SmallVec<[Abs; 2]>,
) -> (Abs, &'a mut [Abs]) {
    // Build new region heights from old regions.
    let mut remaining = height;

    // Negative and zero heights always fit, so just keep them.
    // No backlog is generated.
    if remaining <= Abs::zero() {
        buf.push(remaining);
        return (buf[0], &mut buf[1..]);
    }

    loop {
        // This clamp is safe (min <= max), as 'remaining' won't be negative
        // due to the initial check above (on the first iteration) and due to
        // stopping on 'remaining.approx_empty()' below (for the second
        // iteration onwards).
        let limited = regions.size.y.clamp(Abs::zero(), remaining);
        buf.push(limited);
        remaining -= limited;
        if remaining.approx_empty()
            || !regions.may_break()
            || (!regions.may_progress() && limited.approx_empty())
        {
            break;
        }
        regions.next();
    }

    // If there is still something remaining, apply it to the
    // last region (it will overflow, but there's nothing else
    // we can do).
    if !remaining.approx_empty()
        && let Some(last) = buf.last_mut()
    {
        *last += remaining;
    }

    // Distribute the heights to the first region and the
    // backlog. There is no last region, since the height is
    // fixed.
    (buf[0], &mut buf[1..])
}
