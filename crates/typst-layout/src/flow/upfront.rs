use typst_library::diag::SourceResult;
use typst_library::layout::{Abs, Fragment, MultiState, MultiStep, Regions, Size};
use typst_utils::hash128;

use super::Unique;

/// Adapts a layouter that needs all regions upfront, so that it can be laid out
/// one region at a time.
///
/// For each region, it is laid out into all regions again, unless they turned
/// out as predicted: the previous ones, the current one, and the predictions of
/// the upcoming ones. Then, the frame for the current region is extracted. This
/// is not 100% correct: Later regions may have an effect on earlier frames, but
/// those can't change anymore. Then, frames from inconsistent layouts end up
/// next to each other, so that content may be lost or duplicated. It's the best
/// we can do until all layouters are laid out one region at a time.
pub fn layout_upfront(
    regions: Regions,
    state: Option<&MultiState>,
    layout: impl FnOnce(Regions) -> SourceResult<Fragment>,
) -> SourceResult<MultiStep> {
    let Some(state) = state.map(MultiState::get::<Upfront>) else {
        let fragment = layout(regions)?;
        return Ok(step(Upfront {
            first: regions.size.y,
            full: regions.full,
            backlog: vec![],
            min_backlog_len: regions.backlog.len(),
            regions: hash128(&regions),
            fragment: Unique::new(fragment),
        }));
    };

    // The previous regions are unchangeable. The remaining ones are ephemeral
    // and may be replaced.
    let mut previous = state.backlog.clone();
    previous.push(regions.size.y);
    let mut backlog: Vec<_> = previous.iter().chain(regions.backlog).copied().collect();

    // Remove unnecessary backlog items to prevent it from growing
    // unnecessarily, changing the regions' hash.
    while backlog.len() > state.min_backlog_len && backlog.last().copied() == regions.last
    {
        backlog.pop();
    }

    // Build the merged regions.
    let merged = Regions {
        size: Size::new(regions.size.x, state.first),
        expand: regions.expand,
        full: state.full,
        backlog: &backlog,
        last: regions.last,
    };

    let hash = hash128(&merged);
    let fragment = if state.regions == hash {
        state.fragment.clone()
    } else {
        Unique::new(layout(merged)?)
    };

    Ok(step(Upfront {
        first: state.first,
        full: state.full,
        backlog: previous,
        // Ensure that the backlog never shrinks, so that there is most likely a
        // frame for the current region.
        min_backlog_len: state.min_backlog_len.max(backlog.len()),
        regions: hash,
        fragment,
    }))
}

/// Extracts the frame for the current region.
fn step(state: Upfront) -> MultiStep {
    let index = state.backlog.len();
    let frames = state.fragment.as_slice();
    let frame = frames[index].clone();
    let next = (index + 1 < frames.len()).then(|| MultiState::new(state));
    MultiStep { frame, next }
}

/// The state of a layouter that is laid out into all regions upfront.
#[derive(Hash)]
struct Upfront {
    /// The height of the first region.
    first: Abs,
    /// The full height of the first region.
    full: Abs,
    /// The heights of the other regions so far.
    backlog: Vec<Abs>,
    /// The minimum number of regions after the first one to lay out into.
    min_backlog_len: usize,
    /// The hash of all regions that were laid out into.
    regions: u128,
    /// The resulting frames.
    fragment: Unique<Fragment>,
}
