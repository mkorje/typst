//! Deciding how a region of a flow breaks.

use typst_library::diag::SourceResult;
use typst_library::engine::{Engine, Sink};
use typst_library::introspection::{Location, Locator};
use typst_library::layout::{Abs, BreakCost, Frame, Regions};

use super::compose::compose;
use super::{Config, FlowCx, Work};

/// A decision about how a column breaks, which has an alternative.
///
/// The distributor and the composer make decisions with simple rules, like
/// moving a sticky block to the next region together with what follows it, and
/// record them with the index of the column. If the region's breaks turn out
/// to be costly, the alternatives are tried, too (see [`choose`]).
#[derive(Debug, Copy, Clone, Eq, PartialEq)]
pub(super) enum Choice {
    /// The sticky group starting with this child migrated. The alternative
    /// keeps it.
    Migrate(usize),
    /// Widow and orphan prevention ended the column before this line. The
    /// alternative places the line.
    NeedBreak(usize),
    /// The column ended at a cost after this line. The alternative ends it
    /// before the line.
    CutBefore(usize),
    /// The column ended at a cost after this breakable block, which ended in
    /// it. The alternative breaks the block before its last line.
    CutInside(usize),
    /// The entry of this footnote didn't fit together with its reference, so
    /// the reference moved on with it. The alternative keeps the reference and
    /// moves the entry on.
    Defer(Location),
}

/// The costs that flow layout assigns to breaks (see [`BreakCost`]).
pub(super) mod cost {
    /// The penalty for a widow or orphan, times its
    /// [`TextElem::costs`](typst_library::text::TextElem::costs).
    pub const WIDOW_ORPHAN: f64 = 1000.0;
    /// The penalty for a sticky block that ends a region without what follows
    /// it.
    pub const STICKY: f64 = 5000.0;
    /// The penalty for a sticky block that breaks across regions while
    /// something follows it.
    pub const STICKY_SPLIT: f64 = 2000.0;
    /// The soft cost of an empty region (see [`underfull`](super::underfull)).
    pub const UNDERFULL: f64 = 10000.0;
    /// The soft cost of a footnote entry that comes after its reference's
    /// region.
    pub const DEFERRED: f64 = 5000.0;
    /// The soft cost from which on alternatives are tried.
    pub const REVISE: f64 = 100.0;
}

/// The soft cost of leaving `unused` space at the end of a region that is
/// `full` tall when breaking content across regions: the cube of the unused
/// fraction, so that a little unused space hardly matters. Of the layouts
/// nested in a region, the one whose content breaks between its children
/// reports it.
pub(crate) fn underfull(unused: Abs, full: Abs) -> f64 {
    let fraction = (unused.max(Abs::zero()) / full).clamp(0.0, 1.0);
    cost::UNDERFULL * fraction * fraction * fraction
}

/// What composing a region led to, apart from its frame.
#[derive(Debug, Default, Clone)]
pub(super) struct Outcome {
    /// What the region's breaks cost, including those of the children laid out
    /// into it.
    pub cost: BreakCost,
    /// The choices made in the region, with the index of their column.
    pub choices: Vec<(usize, Choice)>,
}

/// How many of a region's choices may be revised together. Some breaks only
/// get better if two choices change, each of which alone looks worse.
const DEPTH: usize = 2;

/// Composes a region of a flow, continuing with the `work`, and decides how it
/// breaks.
///
/// The region is composed with the default of each choice and, where that is
/// costly, with the alternatives. The cheapest result wins, and the defaults
/// win ties. Later regions play no role in this, so a region only depends on
/// where the previous one ended. Flows nested in the region decide for
/// themselves, too.
pub(super) fn choose(
    engine: &mut Engine,
    work: &mut Work,
    cx: &FlowCx,
    config: &Config,
    locator: Locator,
    regions: Regions,
) -> SourceResult<(Frame, BreakCost)> {
    // The sets of choices to revise, in the order in which they are tried:
    // Smaller sets come first, so that fewer revisions win ties.
    let mut sets: Vec<Vec<(usize, Choice)>> = vec![vec![]];
    let mut best: Option<(Frame, Work, BreakCost, Sink)> = None;

    let mut i = 0;
    while let Some(revised) = sets.get(i).cloned() {
        i += 1;

        // Only the side effects of the attempt that is kept count.
        let mut work = work.clone();
        let (result, sink) = engine.isolate(|engine| {
            compose(engine, &mut work, cx, config, locator.relayout(), regions, &revised)
        });
        let (frame, Outcome { cost, choices }) = result?;

        // If the region was costly, also revise one more of its choices.
        if (cost.penalty > 0.0 || cost.soft >= cost::REVISE) && revised.len() < DEPTH {
            for choice in choices {
                let known = |set: &Vec<_>| {
                    set.len() == revised.len() + 1
                        && set.contains(&choice)
                        && revised.iter().all(|other| set.contains(other))
                };
                if !revised.contains(&choice) && !sets.iter().any(known) {
                    let mut set = revised.clone();
                    set.push(choice);
                    sets.push(set);
                }
            }
        }

        if best.as_ref().is_none_or(|(_, _, best, _)| cost.rank() < best.rank()) {
            best = Some((frame, work, cost, sink));
        }
    }

    let (frame, rest, cost, sink) = best.unwrap();
    engine.commit(sink);
    *work = rest;
    Ok((frame, cost))
}
