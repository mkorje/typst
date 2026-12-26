use std::convert::Infallible;
use std::num::NonZeroUsize;

use ecow::EcoVec;
use rustc_hash::FxHashSet;
use typst_library::diag::{SourceDiagnostic, SourceResult};
use typst_library::engine::Engine;
use typst_library::foundations::{Content, NativeElement, Packed, Resolve, Smart};
use typst_library::introspection::{
    Counter, CounterDisplayElem, CounterState, CounterUpdate, Location, Locator,
    SplitLocator, Tag,
};
use typst_library::layout::{
    Abs, Axes, Dir, FixedAlignment, Frame, FrameItem, FrameParent, Inherit, MultiState,
    MultiStep, OuterHAlignment, PlacementScope, Point, Region, Regions, Rel, Size,
};
use typst_library::model::{
    ArtifactKind, FootnoteElem, FootnoteEntry, LineNumberingScope, Numbering,
    ParLineMarker,
};
use typst_syntax::Span;
use typst_utils::{NonZeroExt, Numeric};

use super::distribute::distribute;
use super::{
    Child, Choice, Config, FlowCx, FlowMode, LineNumberConfig, Outcome, PlacedChild,
    Work, cost,
};
use crate::grid::is_empty_frame;

/// A control flow event during layout.
///
/// The type parameter `R` describes the requested relayout.
pub(super) enum RelayoutStop<R = PlacementScope> {
    /// Indicates that the given scope should be relayouted.
    Relayout(R),
    /// A fatal error.
    Error(EcoVec<SourceDiagnostic>),
}

impl<R> From<EcoVec<SourceDiagnostic>> for RelayoutStop<R> {
    fn from(error: EcoVec<SourceDiagnostic>) -> Self {
        Self::Error(error)
    }
}

/// A version of [`PlacementScope`] that is known to be `Parent`.
pub struct ParentScope;

impl From<ParentScope> for PlacementScope {
    fn from(_: ParentScope) -> Self {
        PlacementScope::Parent
    }
}

/// A version of [`PlacementScope`] that is known to be `Column`.
pub struct ColumnScope;

impl From<ColumnScope> for PlacementScope {
    fn from(_: ColumnScope) -> Self {
        PlacementScope::Column
    }
}

/// A control flow event during footnote handling.
pub(super) type FootnoteStop<M = ()> = InsertionStop<ColumnScope, M>;

/// A control flow event during float handling.
pub(super) type FloatStop<M = ()> = InsertionStop<PlacementScope, M>;

/// A control flow event while handling an insertion.
///
/// The type parameter `R` describes the requested relayout. The type parameter
/// `M` controls the [`MigrateOrigin`](Self::MigrateOrigin) variant. When
/// `M = Infallible`, the variant is empty.
pub(super) enum InsertionStop<R, M = ()> {
    /// The insertion changed the available space.
    Relayout(R),
    /// The footnote did not fit with its origin frame.
    MigrateOrigin(M),
    /// A fatal error.
    Error(EcoVec<SourceDiagnostic>),
}

impl<M> From<FootnoteStop<M>> for FloatStop<M> {
    fn from(stop: FootnoteStop<M>) -> Self {
        match stop {
            FootnoteStop::Relayout(ColumnScope) => Self::Relayout(PlacementScope::Column),
            FootnoteStop::MigrateOrigin(migration) => Self::MigrateOrigin(migration),
            FootnoteStop::Error(error) => Self::Error(error),
        }
    }
}

impl<R> From<InsertionStop<R, Infallible>> for RelayoutStop
where
    R: Into<PlacementScope>,
{
    fn from(stop: InsertionStop<R, Infallible>) -> Self {
        match stop {
            InsertionStop::Relayout(r) => Self::Relayout(r.into()),
            InsertionStop::MigrateOrigin(never) => match never {},
            InsertionStop::Error(error) => Self::Error(error),
        }
    }
}

impl<R, M> From<EcoVec<SourceDiagnostic>> for InsertionStop<R, M> {
    fn from(error: EcoVec<SourceDiagnostic>) -> Self {
        Self::Error(error)
    }
}

/// Whether a footnote's origin frame may migrate to the next region.
#[derive(Clone, Copy)]
pub(super) struct Migration<M>(Option<M>);

impl Migration<()> {
    /// Allow the origin frame to migrate.
    pub(super) const ALLOW: Self = Self(Some(()));
}

impl Migration<Infallible> {
    /// Forbid the origin frame from migrating.
    const FORBID: Self = Self(None);
}

impl<M> Migration<M> {
    /// Forbid the origin frame from migrating.
    fn forbid(&mut self) {
        self.0 = None;
    }

    /// Disable migration and return the previous setting.
    fn take(&mut self) -> Self {
        Self(self.0.take())
    }

    /// Extract the inner value, if migration is allowed.
    fn into_inner(self) -> Option<M> {
        self.0
    }
}

/// Where a frame comes from, which determines what happens if the entry of a
/// footnote referenced in it doesn't fit.
#[derive(Copy, Clone)]
pub(super) enum Origin {
    /// An atomic frame, like a line. It migrates as a whole.
    Atomic,
    /// The breakable child with the given index. It breaks before the
    /// reference (see [`Cut`]).
    Breakable(usize),
    /// An absolutely placed child. It stays, and the entry follows it.
    Placed,
}

/// A request that a breakable child break before a footnote reference, so that
/// the reference moves on with its entry.
///
/// The break isn't taken if the child then doesn't keep the references before
/// this one, or if nothing of it would be left in a region although moving on
/// doesn't help.
#[derive(Clone)]
pub(super) struct Cut {
    /// The index of the child.
    child: usize,
    /// The footnote.
    pub note: Location,
    /// The height to lay out the child with, so that the reference's line
    /// doesn't fit, but the one before does.
    pub height: Abs,
    /// The footnotes referenced before this one in the child's frame. They must
    /// stay in it, since their entries may already be in the column.
    keep: Vec<Location>,
    /// The choice to break the child, if it is one.
    choice: Option<Choice>,
}

impl Cut {
    /// Whether the child's `frame` keeps the references that must stay in it.
    pub fn keeps(&self, frame: &Frame) -> bool {
        if self.keep.is_empty() {
            return true;
        }
        let found = find_in_frame::<FootnoteElem>(frame);
        self.keep
            .iter()
            .all(|loc| found.iter().any(|(_, note)| note.location() == Some(*loc)))
    }
}

/// Composes the contents of a single page/region. A region can have multiple
/// columns/subregions.
///
/// The composer is primarily concerned with layout of out-of-flow insertions
/// (floats and footnotes). It does this in per-page and per-column loops that
/// rerun when an insertion affects the regions available to the distributor,
/// or when balancing columns.
///
/// To lay out the in-flow contents of individual subregions, the composer
/// invokes [distribution](distribute()).
///
/// For the choices that are `revised`, the alternative is taken.
pub(super) fn compose(
    engine: &mut Engine,
    work: &mut Work,
    cx: &FlowCx,
    config: &Config,
    locator: Locator,
    regions: Regions,
    revised: &[(usize, Choice)],
) -> SourceResult<(Frame, Outcome)> {
    Composer {
        engine,
        cx,
        config,
        page_base: regions.base(),
        revised,
        column: 0,
        page_insertions: Insertions::default(),
        column_insertions: Insertions::default(),
        column_balancing_height: None,
        work,
        footnote_spill: None,
        footnote_queue: vec![],
        evicted: vec![],
        cuts: vec![],
        outcome: Outcome::default(),
    }
    .page(locator, regions)
}

/// State for composition.
///
/// Sadly, we need that many lifetimes because &mut references are invariant and
/// it would force the lifetimes of various things to be equal if they
/// shared a lifetime.
///
/// The only interesting lifetime is 'a, which is that of the flow's children.
pub struct Composer<'a, 'x, 'y> {
    pub engine: &'x mut Engine<'y>,
    pub work: &'x mut Work,
    pub cx: &'x FlowCx<'a>,
    pub config: &'x Config<'x>,
    revised: &'x [(usize, Choice)],
    pub outcome: Outcome,
    pub column: usize,
    page_base: Size,
    page_insertions: Insertions<'a>,
    column_insertions: Insertions<'a>,
    column_balancing_height: Option<Abs>,
    // These are here because they have to survive relayout (we could lose the
    // footnotes otherwise). For floats, we revisit them anyway, so it's okay to
    // use `work.floats` directly. This is not super clean; probably there's a
    // better way.
    footnote_spill: Option<FootnoteSpill>,
    footnote_queue: Vec<Packed<FootnoteElem>>,
    // Footnotes whose entries can't be in the current column, since their
    // references aren't, and breaks before references requested in it. They
    // also survive relayout.
    evicted: Vec<Location>,
    cuts: Vec<Cut>,
}

impl Composer<'_, '_, '_> {
    /// Lay out a container/page region, including container/page insertions.
    fn page(
        mut self,
        locator: Locator,
        regions: Regions,
    ) -> SourceResult<(Frame, Outcome)> {
        // This loop can restart region layout when requested to do so by a
        // `RelayoutStop::Relayout(ParentScope)`. This happens when there is a
        // parent-scoped float or when balancing columns.
        let checkpoint = self.work.clone();
        let output = loop {
            self.outcome = Outcome::default();

            // Shrink the available space by the space used by page
            // insertions.
            let mut pod = regions;
            pod.size.y -= self.page_insertions.height();

            match self.page_contents(locator.relayout(), pod) {
                Ok(frame) => break frame,
                Err(RelayoutStop::Relayout(ParentScope)) => {
                    *self.work = checkpoint.clone();
                }
                Err(RelayoutStop::Error(err)) => return Err(err),
            }
        };
        drop(checkpoint);

        let frame = self.page_insertions.finalize(self.work, self.config, output, None);
        Ok((frame, self.outcome))
    }

    /// Lay out the inner contents of a container/page.
    fn page_contents(
        &mut self,
        locator: Locator,
        regions: Regions,
    ) -> Result<Frame, RelayoutStop<ParentScope>> {
        // No point in create column regions, if there's just one!
        if self.config.columns.count == 1 {
            return self.column(locator, regions).map(|(frame, ..)| frame);
        }

        // Create a backlog for multi-column layout.
        let column_height = regions.size.y;
        let backlog: Vec<_> = std::iter::once(&column_height)
            .chain(regions.backlog)
            .flat_map(|&h| std::iter::repeat_n(h, self.config.columns.count))
            .skip(1)
            .collect();

        // Subregions for column layout.
        let mut inner = Regions {
            size: Size::new(self.config.columns.width, column_height),
            backlog: &backlog,
            expand: Axes::new(true, regions.expand.y),
            ..regions
        };

        // The size of the merged frame hosting multiple columns.
        let size = Size::new(
            regions.size.x,
            if regions.expand.y { regions.size.y } else { Abs::zero() },
        );

        let mut output = Frame::hard(size);
        let mut offset = Abs::zero();
        let mut locator = locator.split();
        let mut total_used_height = Abs::zero();
        let mut last_column_separator_height = None;

        // Lay out the columns and stitch them together.
        for i in 0..self.config.columns.count {
            self.column = i;
            let (frame, used_height, column_separator_height) =
                self.column(locator.next(&()), inner)?;
            total_used_height += used_height;

            if !regions.expand.y {
                output.size_mut().y.set_max(frame.height());
            }

            // Column separator between this and the previous column.
            if let Some(separator) = &self.config.columns.separator
                && let Some(last_separator_height) = last_column_separator_height
                && !column_separator_height.min(last_separator_height).is_zero()
            {
                let mid = offset + 0.5 * self.config.columns.gutter;
                let x = if self.config.columns.dir == Dir::LTR {
                    mid
                } else {
                    regions.size.x - mid
                };
                let height = column_separator_height.max(last_separator_height);
                let frame = layout_column_separator(
                    self.engine,
                    separator,
                    self.config,
                    Size::new(self.config.columns.gutter, height),
                )?;
                output.prepend_frame(
                    // Prepend so it's behind both adjacent columns.
                    Point::with_x(x - 0.5 * frame.width()),
                    frame,
                );
            }
            last_column_separator_height = Some(column_separator_height);
            if i > 0 {
                offset += self.config.columns.gutter;
            }

            let width = frame.width();
            let x = if self.config.columns.dir == Dir::LTR {
                offset
            } else {
                regions.size.x - offset - width
            };
            offset += width;

            // During distribution, the baseline of the region is set to the
            // baseline of the first frame - e.g., the first paragraph line.
            // However, this does not propagate outwards unless we also update
            // the baseline of the column that region is in.
            if i == 0 && frame.has_baseline() {
                output.set_baseline(frame.baseline());
            }

            output.push_frame(Point::with_x(x), frame);
            inner.next();
        }

        // Column balancing with re-layout
        if self.config.columns.balanced && self.work.done() {
            let height = total_used_height / self.config.columns.count as f64;
            if self.column_balancing_height.is_none_or(|h| h < height) {
                self.column_balancing_height = Some(height);
                return Err(RelayoutStop::Relayout(ParentScope));
            }
        }

        Ok(output)
    }

    /// Lay out a column, including column insertions.
    ///
    /// On success, returns a tuple of
    /// - `0`: The laid out frame.
    /// - `1`: The height actually used by the inner contents (used for column
    ///   balancing logic).
    /// - `2`: The height the column separator (if any) should have.
    fn column(
        &mut self,
        locator: Locator,
        regions: Regions,
    ) -> Result<(Frame, Abs, Abs), RelayoutStop<ParentScope>> {
        // Reset column insertion when starting a new column.
        self.column_insertions = Insertions::default();

        // Process footnote spill.
        if let Some(spill) = self.work.footnote_spill.take() {
            self.footnote_spill(spill, regions)?;
        }

        // This loop can restart column layout when requested to do so by a
        // `RelayoutStop::Relayout(PlacementScope::Column)`. This happens when a
        // column-scoped float or footnote is added, or when a breakable child
        // should break before a footnote reference (see `Cut`).
        //
        // It also restarts from scratch if a footnote's entry was laid out into
        // the column, but its reference then ended up in a later one. The
        // footnote is then evicted from the column: When its reference comes
        // up again, it moves on with its entry if possible, and otherwise, the
        // entry is queued. This way, an entry never comes before its reference.
        self.evicted.clear();
        self.cuts.clear();
        let checkpoint = self.work.clone();
        let outcome = self.outcome.clone();
        let insertions = (
            self.column_insertions.clone(),
            self.footnote_spill.clone(),
            self.footnote_queue.clone(),
        );
        let (inner, used_height) = loop {
            self.outcome = outcome.clone();

            // Shrink the available space by the space used by column
            // insertions.
            let mut pod = regions;
            pod.size.y -= self.column_insertions.height();

            // For column balancing, only consider space taken by floats, not footnotes
            let float_height = self.column_insertions.float_height();
            let balancing_target = if self.column < self.config.columns.count - 1 {
                self.column_balancing_height.map(|h| h - float_height)
            } else {
                None
            };

            match self.column_contents(pod, balancing_target) {
                Ok((frame, used_height)) => {
                    if !self.evict_footnotes(&checkpoint, &frame) {
                        break (frame, used_height + float_height);
                    }
                    *self.work = checkpoint.clone();
                    (self.column_insertions, self.footnote_spill, self.footnote_queue) =
                        insertions.clone();
                }
                Err(RelayoutStop::Relayout(PlacementScope::Column)) => {
                    *self.work = checkpoint.clone();
                }
                Err(RelayoutStop::Relayout(PlacementScope::Parent)) => {
                    return Err(RelayoutStop::Relayout(ParentScope));
                }
                Err(RelayoutStop::Error(error)) => {
                    return Err(RelayoutStop::Error(error));
                }
            }
        };
        drop(checkpoint);

        let column_separator_height = if self.column_insertions.bottom_floats.is_empty() {
            used_height
        } else {
            self.column_balancing_height
                .unwrap_or(inner.height() + self.column_insertions.float_height())
        };

        self.work.footnotes.extend(self.footnote_queue.drain(..));
        if let Some(spill) = self.footnote_spill.take() {
            self.work.footnote_spill = Some(spill);
        }

        let insertions = std::mem::take(&mut self.column_insertions);
        let mut output = insertions.finalize(
            self.work,
            self.config,
            inner,
            self.column_balancing_height,
        );

        // Lay out per-column line numbers.
        if let Some(line_config) = &self.config.line_numbers {
            layout_line_numbers(
                self.engine,
                self.config,
                line_config,
                locator,
                self.column,
                &mut output,
            )?;
        }

        Ok((output, used_height, column_separator_height))
    }

    /// Evicts footnotes from the current column whose entries were laid out
    /// into it, but whose references are neither in its in-flow content
    /// (`inner`) or insertions nor in an earlier column. Returns whether there
    /// are any.
    fn evict_footnotes(&mut self, checkpoint: &Work, inner: &Frame) -> bool {
        if self.column_insertions.notes.is_empty() && self.footnote_queue.is_empty() {
            return false;
        }

        let mut found = vec![];
        let insertions = [&self.column_insertions, &self.page_insertions];
        for frame in insertions.iter().flat_map(|area| area.frames()).chain([inner]) {
            find_in_frame_impl::<FootnoteElem>(&mut found, frame, Abs::zero());
        }
        let referenced: FxHashSet<Location> = found
            .iter()
            .map(|(_, note)| note)
            .chain(&checkpoint.footnotes)
            .filter_map(|note| note.location())
            .collect();

        let evicted = self.evicted.len();
        let notes = self.column_insertions.notes.iter();
        self.evicted.extend(notes.filter(|loc| !referenced.contains(loc)));
        if self.evicted.len() > evicted {
            return true;
        }

        // Queued footnotes whose references moved on, too, are handled again
        // when their references come up. The others come after them.
        self.footnote_queue
            .retain(|note| note.location().is_some_and(|loc| referenced.contains(&loc)));
        self.outcome.cost.soft += cost::DEFERRED * self.footnote_queue.len() as f64;
        false
    }

    /// Lay out the inner contents of a column.
    ///
    /// Pending floats and footnotes are also laid out at this step. For those,
    /// however, we forbid footnote migration (moving the frame containing the
    /// footnote reference if the corresponding entry doesn't fit), allowing
    /// the footnote invariant to be broken, as it would require handling a
    /// [`FootnoteStop::MigrateOrigin`] at this point, but that is exclusively
    /// handled by the distributor.
    fn column_contents(
        &mut self,
        regions: Regions,
        balancing_target: Option<Abs>,
    ) -> Result<(Frame, Abs), RelayoutStop> {
        // Process pending footnotes.
        for note in std::mem::take(&mut self.work.footnotes) {
            self.footnote(
                note,
                &mut regions.clone(),
                Abs::zero(),
                Migration::FORBID,
                Migration::FORBID,
                None,
            )?;
        }

        // Process pending floats.
        for index in std::mem::take(&mut self.work.floats) {
            self.float(index, &regions, false, Migration::FORBID)?;
        }

        distribute(self, regions, balancing_target)
    }

    /// Lays out an item with floating placement.
    ///
    /// This is called from within [`distribute()`]. When the float fits, this
    /// returns an `Err(FloatStop::Relayout(..))`, which bubbles all the way
    /// through distribution and is handled in [`Self::page`] or
    /// [`Self::column`] (depending on `placed.scope`).
    ///
    /// When the float does not fit, it is queued into `work.floats`. The
    /// value of `clearance` indicates that between the float and flow content
    /// is needed --- it is set if there are already distributed items.
    ///
    /// The value of `migration` determines whether footnotes within the float
    /// should be allowed to prompt its migration if they don't fit in order to
    /// respect the footnote invariant (entries in the same page as the
    /// references), triggering [`FloatStop::MigrateOrigin`]. This is usually
    /// [`Migration::ALLOW`] within the distributor, as it can handle that
    /// particular flow event, and [`Migration::FORBID`] elsewhere.
    pub fn float<M: Copy>(
        &mut self,
        index: usize,
        regions: &Regions,
        clearance: bool,
        migration: Migration<M>,
    ) -> Result<(), FloatStop<M>> {
        let Child::Placed(placed) = &self.cx.children[index] else {
            unreachable!("child is not a placed element");
        };

        // If the float is already processed, skip it.
        let loc = placed.location();
        if self.skipped(loc) {
            return Ok(());
        }

        // If there is already a queued float, queue this one as well. We
        // don't want to disrupt the order.
        if !self.work.floats.is_empty() {
            self.work.floats.push(index);
            return Ok(());
        }

        // Determine the base size of the chosen scope.
        let base = match placed.scope {
            PlacementScope::Column => regions.base(),
            PlacementScope::Parent => self.page_base,
        };

        // Lay out the placed element.
        let frame = placed.layout(self.engine, self.cx, base)?;

        // Determine the remaining space in the scope. This is exact for column
        // placement, but only an approximation for page placement.
        let remaining = match placed.scope {
            PlacementScope::Column => regions.size.y,
            PlacementScope::Parent => {
                let remaining: Abs = regions
                    .iter()
                    .map(|size| size.y)
                    .take(self.config.columns.count - self.column)
                    .sum();
                remaining / self.config.columns.count as f64
            }
        };

        // We only require clearance if there is other content.
        let clearance = if clearance { placed.clearance } else { Abs::zero() };
        let need = frame.height() + clearance;

        // If the float doesn't fit, queue it for the next region.
        if !remaining.fits(need) && regions.may_progress() {
            self.work.floats.push(index);
            return Ok(());
        }

        // Handle footnotes in the float.
        self.footnotes(regions, &frame, need, Origin::Atomic, migration)?;

        // Determine the float's vertical alignment. We can unwrap the inner
        // `Option` because `Custom(None)` is checked for during collection.
        let align_y = placed.align_y.map(Option::unwrap).unwrap_or_else(|| {
            // When the float's vertical midpoint would be above the middle of
            // the page if it were layouted in-flow, we use top alignment.
            // Otherwise, we use bottom alignment.
            let used = base.y - remaining;
            let half = need / 2.0;
            let ratio = (used + half) / base.y;
            if ratio <= 0.5 { FixedAlignment::Start } else { FixedAlignment::End }
        });

        // Select the insertion area where we'll put this float.
        let area = match placed.scope {
            PlacementScope::Column => &mut self.column_insertions,
            PlacementScope::Parent => &mut self.page_insertions,
        };

        // Put the float there.
        area.push_float(placed, frame, align_y);
        area.skips.push(loc);

        // Trigger relayout.
        Err(FloatStop::Relayout(placed.scope))
    }

    /// Lays out footnotes in the `frame` if this is the root flow and there are
    /// any. The value of `origin` indicates what produced the frame. The
    /// footnotes in an atomic frame need all of it.
    ///
    /// The value of `migration` indicates whether footnote migration should be
    /// possible (at least for the first footnote found in the frame, as it is
    /// forbidden for the second footnote onwards). It is usually
    /// [`Migration::ALLOW`] within the distributor and [`Migration::FORBID`]
    /// elsewhere, as the distributor can handle [`FootnoteStop::MigrateOrigin`]
    /// which is returned when migration is requested.
    pub fn footnotes<M: Copy>(
        &mut self,
        regions: &Regions,
        frame: &Frame,
        flow_need: Abs,
        origin: Origin,
        mut migration: Migration<M>,
    ) -> Result<(), FootnoteStop<M>> {
        // Footnotes are only supported at the root level.
        if self.config.mode != FlowMode::Root {
            return Ok(());
        }

        // Search for footnotes.
        let mut notes = vec![];
        for &i in &self.work.tags {
            let Child::Tag(Tag::Start(elem, _)) = &self.cx.children[i] else { continue };
            let Some(note) = elem.to_packed::<FootnoteElem>() else { continue };
            notes.push((Abs::zero(), note.clone()));
        }
        let tags = notes.len();
        find_in_frame_impl::<FootnoteElem>(&mut notes, frame, Abs::zero());
        if notes.is_empty() {
            return Ok(());
        }

        let mut relayout = false;
        let mut regions = *regions;

        // The first footnote's origin frame should be migratable if the region
        // may progress (already checked by the footnote function) and if the
        // origin frame is atomic (checked here). Evicted footnotes may also
        // move a placed origin. A breakable child never migrates, since its
        // remains would be lost, but it may break before the footnote.
        let mut evicted = migration;
        if !matches!(origin, Origin::Atomic) {
            migration.forbid();
        }
        if matches!(origin, Origin::Breakable(_)) {
            evicted.forbid();
        }

        for (i, (y, elem)) in notes.iter().enumerate() {
            // The amount of space used by the in-flow content that contains the
            // footnote marker. For an atomic frame, it's the full height.
            // Otherwise, it's the y position of the marker.
            let flow_need = if matches!(origin, Origin::Atomic) { flow_need } else { *y };

            // A breakable child only breaks before the first marker on a line.
            let mut cut = None;
            if let Origin::Breakable(child) = origin
                && i >= tags
                && (i == 0 || !notes[i - 1].0.approx_eq(*y))
            {
                let before = notes[tags..i].iter();
                cut = Some(Cut {
                    child,
                    note: elem.location().unwrap(),
                    height: (*y - Abs::pt(0.5)).max(Abs::zero()),
                    keep: before.filter_map(|(_, note)| note.location()).collect(),
                    choice: None,
                });
            }

            // We only migrate the origin frame if the first footnote's first
            // line didn't fit.
            let migration = migration.take();
            let evicted = evicted.take();

            let cuts = self.cuts.len();
            match self.footnote(
                elem.clone(),
                &mut regions,
                flow_need,
                migration,
                evicted,
                cut,
            ) {
                // The footnote was already processed or queued.
                Ok(()) => {}
                // If a breakable child will break before this footnote, the ones
                // after it don't matter.
                Err(FootnoteStop::Relayout(ColumnScope)) if self.cuts.len() > cuts => {
                    return Err(FootnoteStop::Relayout(ColumnScope));
                }
                // First handle more footnotes before relayouting.
                Err(FootnoteStop::Relayout(ColumnScope)) => relayout = true,
                // Either of
                // - A `FootnoteStop::MigrateOrigin` indicating that the frame's
                //   origin element should migrate to uphold the footnote
                //   invariant.
                // - A fatal error.
                err => return err,
            }
        }

        // If this is set, we laid out at least one footnote, so we need a
        // relayout.
        if relayout {
            return Err(FootnoteStop::Relayout(ColumnScope));
        }

        Ok(())
    }

    /// Handles a single footnote.
    ///
    /// If its entry doesn't fit, its reference moves on by `migration` (or
    /// `evicted` if the footnote was evicted from the column) or by a `cut`.
    fn footnote<M: Copy>(
        &mut self,
        elem: Packed<FootnoteElem>,
        regions: &mut Regions,
        flow_need: Abs,
        migration: Migration<M>,
        evicted: Migration<M>,
        cut: Option<Cut>,
    ) -> Result<(), FootnoteStop<M>> {
        // Ignore reference footnotes and already processed ones.
        let loc = elem.location().unwrap();
        if elem.is_ref() || self.skipped(loc) {
            return Ok(());
        }

        // If the footnote was evicted from this column, its reference moves on
        // with it. That is a choice, whose alternative is to queue the entry.
        if self.evicted.contains(&loc) {
            let choice = Some(Choice::Defer(loc));
            if let Some(stop) = self.move_reference(regions, evicted, cut, choice) {
                return Err(stop);
            }
            self.footnote_queue.push(elem);
            return Ok(());
        }

        // If there is already a queued spill or footnote, queue this one as
        // well. We don't want to disrupt the order.
        if self.footnote_spill.is_some() || !self.footnote_queue.is_empty() {
            self.footnote_queue.push(elem);
            return Ok(());
        }

        // If there weren't any footnotes so far, account for the footnote
        // separator.
        let mut separator = None;
        let mut separator_need = Abs::zero();
        if self.column_insertions.footnotes.is_empty() {
            let frame =
                layout_footnote_separator(self.engine, self.config, regions.base())?;
            separator_need += self.config.footnote.clearance + frame.height();
            separator = Some(frame);
        }

        // Prepare regions for the footnote.
        let mut pod = *regions;
        pod.expand.y = false;
        pod.size.y -= flow_need + separator_need + self.config.footnote.gap;

        // Layout the footnote entry's first part. The rest of it is laid out
        // in the following regions, once their space is known.
        let MultiStep { frame: first, next, .. } =
            layout_footnote(self.engine, self.config, &elem, pod, None)?;

        // Find nested footnotes in this part of the entry.
        let nested = find_in_frame::<FootnoteElem>(&first);
        let note_need = self.config.footnote.gap + first.height();

        // If the first frame is empty, then none of its content fit. If
        // possible, we then migrate the origin frame to the next region to
        // uphold the footnote invariant (that marker and entry are on the same
        // page). If not, we just queue the footnote for the next page, but
        // only if that would actually make a difference (that is, if the
        // footnote isn't alone in the page after not fitting in any previous
        // pages, as it probably won't ever fit then).
        //
        // Note that a non-zero flow need also indicates that queueing would
        // make a difference, because the flow need is subtracted from the
        // available height in the entry's pod even if what caused that need
        // wasn't considered for the input `regions`. For example, floats just
        // pass the `regions` they received along to their footnotes, which
        // don't take into account the space occupied by the floats themselves,
        // but they do indicate their footnotes have a non-zero flow need, so
        // queueing them can matter as, in the following pages, the flow need
        // will be set to zero and the footnote will be alone in the page.
        // Then, `may_progress()` will also be false (this time, correctly) and
        // the footnote is laid out, as queueing wouldn't improve the lack of
        // space anymore and would result in an infinite loop.
        //
        // However, it is worth noting that migration does take into account
        // the original region, before inserting what prompted the flow need.
        // Logically, if moving the original frame can't improve the lack of
        // space, then migration should be inhibited. The space occupied by the
        // original frame is not relevant for that check. Therefore,
        // `regions.may_progress()` must still be checked separately for
        // migration, regardless of the presence of flow need.
        if first.is_empty() && next.is_some() {
            if let Some(stop) = self.move_reference(regions, migration, cut, None) {
                return Err(stop);
            } else if regions.may_progress() || !flow_need.is_zero() {
                self.footnote_queue.push(elem);
                return Ok(());
            }
        }

        // Save the separator.
        let area = &mut self.column_insertions;
        if let Some(frame) = separator {
            area.push_footnote_separator(self.config, frame);
            regions.size.y -= separator_need;
        }

        // Save the footnote's frame.
        area.push_footnote(self.config, first);
        area.skips.push(loc);
        area.notes.push(loc);
        regions.size.y -= note_need;

        // Save the spill.
        if let Some(state) = next {
            self.footnote_spill = Some(FootnoteSpill { elem, state });
        }

        // Lay out nested footnotes.
        for (_, note) in nested {
            match self.footnote(note, regions, flow_need, migration, evicted, None) {
                // This footnote was already processed or queued.
                Ok(()) => {}
                // Footnotes always request a relayout when processed for the
                // first time, so we ignore a relayout request since we're
                // about to do so afterwards. Without this check, the first
                // inner footnote interrupts processing of the following ones.
                Err(FootnoteStop::Relayout(ColumnScope)) => {}
                // Either of
                // - A `FootnoteStop::MigrateOrigin` indicating that the frame's
                //   origin element should migrate to uphold the footnote
                //   invariant.
                // - A fatal error.
                err => return err,
            }
        }

        // Since we laid out a footnote, we need a relayout.
        Err(FootnoteStop::Relayout(ColumnScope))
    }

    /// Lays out the next part of a footnote entry that didn't fully fit
    /// into the previous region at the top of the column's footnote area.
    fn footnote_spill(
        &mut self,
        spill: FootnoteSpill,
        regions: Regions,
    ) -> SourceResult<()> {
        let area = &mut self.column_insertions;

        // Create and save the separator.
        let separator =
            layout_footnote_separator(self.engine, self.config, regions.base())?;
        area.push_footnote_separator(self.config, separator);

        // Lay out the entry's next part into the space left in the column
        // below the separator. It is predicted to continue in a whole column.
        // If not even its first line fits, it gets the whole column, which it
        // is predicted to continue in, too. Since moving on to another region
        // then doesn't help, the part holds at least some content even if
        // nothing fits, so that the entry makes progress. It then overflows
        // the separator, but stays in the column.
        let full = regions.size.y;
        let below = full - area.height() - self.config.footnote.gap;
        let part = |engine: &mut Engine, height| {
            let pod = Regions {
                size: Size::new(regions.size.x, height),
                expand: Axes::new(regions.expand.x, false),
                full: regions.full,
                backlog: &[],
                last: Some(full),
            };
            layout_footnote(engine, self.config, &spill.elem, pod, Some(&spill.state))
        };
        let (step, sink) = self.engine.isolate(|engine| part(engine, below));
        let mut step = step?;
        if is_empty_frame(&step.frame) && step.next.is_some() {
            step = part(self.engine, full)?;
        } else {
            self.engine.commit(sink);
        }
        let MultiStep { frame, next, .. } = step;

        // Footnotes referenced in this part are laid out after it, in this
        // column if possible. They come before queued footnotes, which were
        // only queued since this entry didn't fit, so they come after it.
        let nested = find_in_frame::<FootnoteElem>(&frame);
        if !nested.is_empty() {
            let queued = std::mem::take(&mut self.work.footnotes);
            self.work.footnotes =
                nested.into_iter().map(|(_, note)| note).chain(queued).collect();
        }

        // Save the footnote's frame.
        self.column_insertions.push_footnote(self.config, frame);

        // Save the spill.
        if let Some(state) = next {
            self.footnote_spill = Some(FootnoteSpill { elem: spill.elem, state });
        }

        Ok(())
    }

    /// Moves a footnote's reference on together with its entry, if possible:
    /// Its origin breaks before it or migrates. Returns the stop to do so.
    ///
    /// This is a rule rather than a `choice` if the entry doesn't fit below the
    /// reference: Keeping them together takes precedence over preferences like
    /// headings sticking to what follows them.
    fn move_reference<M: Copy>(
        &mut self,
        regions: &Regions,
        migration: Migration<M>,
        cut: Option<Cut>,
        choice: Option<Choice>,
    ) -> Option<FootnoteStop<M>> {
        if choice.is_some_and(|choice| self.revised(choice)) {
            return None;
        }

        if let Some(cut) = cut {
            // If the child already breaks before the reference in this column,
            // but it is there again, there's nothing we can do.
            if self.cuts.iter().any(|other| other.note == cut.note) {
                return None;
            }
            self.cuts.push(Cut { choice, ..cut });
            return Some(FootnoteStop::Relayout(ColumnScope));
        }

        let m = migration.into_inner().filter(|_| regions.may_progress())?;
        self.outcome
            .choices
            .extend(choice.map(|choice| (self.column, choice)));
        Some(FootnoteStop::MigrateOrigin(m))
    }

    /// The highest of the requested breaks of a breakable child in the current
    /// column, if any, and the choices that are made by taking it.
    pub fn cut_of(&self, child: usize) -> Option<(Cut, Vec<Choice>)> {
        let cuts = self.cuts.iter().filter(|cut| cut.child == child);
        let highest = cuts.clone().min_by_key(|cut| cut.height)?.clone();
        Some((highest, cuts.filter_map(|cut| cut.choice).collect()))
    }

    /// Checks whether an insertion was already processed and doesn't need to be
    /// handled again.
    fn skipped(&self, loc: Location) -> bool {
        self.work.skips.binary_search(&loc.into()).is_ok()
            || self.page_insertions.skips.contains(&loc)
            || self.column_insertions.skips.contains(&loc)
    }

    /// The amount of width needed by insertions.
    pub fn insertion_width(&self) -> Abs {
        self.column_insertions.width.max(self.page_insertions.width)
    }

    /// Whether the alternative of a choice made in the current column is taken.
    pub fn revised(&self, choice: Choice) -> bool {
        self.revised.contains(&(self.column, choice))
    }
}

/// Lay out the footnote separator, typically a line.
fn layout_footnote_separator(
    engine: &mut Engine,
    config: &Config,
    base: Size,
) -> SourceResult<Frame> {
    crate::layout_frame(
        engine,
        &config.footnote.separator,
        Locator::root(),
        config.shared,
        Region::new(base, Axes::new(config.footnote.expand, false)),
    )
}

/// Lay out a part of a footnote entry, continuing from the `state` of the
/// previous part, if any.
fn layout_footnote(
    engine: &mut Engine,
    config: &Config,
    elem: &Packed<FootnoteElem>,
    pod: Regions,
    state: Option<&MultiState>,
) -> SourceResult<MultiStep> {
    let loc = elem.location().unwrap();
    let mut step = crate::flow::layout_fragment_step(
        engine,
        &FootnoteEntry::new(elem.clone())
            .pack()
            .spanned(elem.span())
            // We attach a well-known derived location to the entry so that the
            // note can link to this entry without first querying for it.
            .located(loc.variant(1)),
        Locator::synthesize(loc),
        config.shared,
        pod,
        state,
    )?;
    step.frame.set_parent(FrameParent::new(loc, Inherit::No));
    Ok(step)
}

/// A footnote entry that didn't fully fit into a region.
#[derive(Clone, Hash)]
pub struct FootnoteSpill {
    /// The footnote.
    elem: Packed<FootnoteElem>,
    /// Where its entry continues.
    state: MultiState,
}

/// Lay out the column separator, typically a line.
fn layout_column_separator(
    engine: &mut Engine,
    separator: &Content,
    config: &Config,
    base: Size,
) -> SourceResult<Frame> {
    crate::layout_frame(
        engine,
        separator,
        Locator::root(),
        config.shared,
        Region::new(base, Axes::splat(true)),
    )
}

/// An additive list of insertions.
#[derive(Default, Clone)]
struct Insertions<'a> {
    top_floats: Vec<(&'a PlacedChild, Frame)>,
    bottom_floats: Vec<(&'a PlacedChild, Frame)>,
    footnotes: Vec<Frame>,
    footnote_separator: Option<Frame>,
    top_size: Abs,
    bottom_size: Abs,
    footnote_size: Abs,
    width: Abs,
    skips: Vec<Location>,
    /// The footnotes whose entries were laid out into the area (not counting
    /// continued entries).
    notes: Vec<Location>,
}

impl<'a> Insertions<'a> {
    /// Add a float to the top or bottom area.
    fn push_float(
        &mut self,
        placed: &'a PlacedChild,
        frame: Frame,
        align_y: FixedAlignment,
    ) {
        self.width.set_max(frame.width());

        let amount = frame.height() + placed.clearance;
        let pair = (placed, frame);

        if align_y == FixedAlignment::Start {
            self.top_size += amount;
            self.top_floats.push(pair);
        } else {
            self.bottom_size += amount;
            self.bottom_floats.push(pair);
        }
    }

    /// Add a footnote to the bottom area.
    fn push_footnote(&mut self, config: &Config, frame: Frame) {
        self.width.set_max(frame.width());
        self.footnote_size += config.footnote.gap + frame.height();
        self.footnotes.push(frame);
    }

    /// The frames of the floats and footnote entries in the area.
    fn frames(&self) -> impl Iterator<Item = &Frame> {
        self.top_floats
            .iter()
            .chain(&self.bottom_floats)
            .map(|(_, frame)| frame)
            .chain(&self.footnotes)
    }

    /// Add a footnote separator to the bottom area.
    fn push_footnote_separator(&mut self, config: &Config, frame: Frame) {
        self.width.set_max(frame.width());
        self.footnote_size += config.footnote.clearance + frame.height();
        self.footnote_separator = Some(frame);
    }

    /// The combined height of the top and bottom area (including clearances).
    /// Subtracting this from the total region size yields the available space
    /// for distribution.
    fn height(&self) -> Abs {
        self.top_size + self.bottom_size + self.footnote_size
    }

    /// The combined height of the top and bottom area for floats (including
    /// clearances) but excluding footnotes.
    fn float_height(&self) -> Abs {
        self.top_size + self.bottom_size
    }

    /// Produce a frame for the full region based on the `inner` frame produced
    /// by distribution or column layout.
    fn finalize(
        self,
        work: &mut Work,
        config: &Config,
        inner: Frame,
        column_height: Option<Abs>,
    ) -> Frame {
        work.extend_skips(&self.skips);

        if self.top_floats.is_empty()
            && self.bottom_floats.is_empty()
            && self.footnote_separator.is_none()
            && self.footnotes.is_empty()
        {
            return inner;
        }

        let size = inner.size() + Size::with_y(self.height());
        let mut output = Frame::soft(size);

        let mut offset_top = Abs::zero();
        for (placed, frame) in self.top_floats {
            let x = placed.align_x.position(size.x - frame.width());
            let y = offset_top;
            let delta = placed.delta.zip_map(size, Rel::relative_to).to_point();
            offset_top += frame.height() + placed.clearance;
            output.push_frame(Point::new(x, y) + delta, frame);
        }

        // Technically, if the flow has floats and footnotes, it's probably not
        // going to be within a block but correspond to the main page flow,
        // where the baseline doesn't matter. However, we'd keep the baseline
        // correct anyways in case future enhancements enable deeper
        // manipulation of this flow.
        if inner.has_baseline() {
            output.set_baseline(self.top_size + inner.baseline());
        }

        output.push_frame(Point::with_y(self.top_size), inner);

        // We put floats first and then footnotes. This differs from what LaTeX
        // does and is a little inconsistent w.r.t column vs page floats (page
        // floats are below footnotes because footnotes are per column), but
        // it's what most people (including myself) seem to intuitively expect.
        // We experimented with the LaTeX ordering in 0.12.0-rc1, but folks were
        // surprised and considered this strange. In LaTeX, it can be changed
        // with `\usepackage[bottom]{footmisc}`. We could also consider adding
        // configuration in the future.

        let mut float_offset_bottom =
            column_height.unwrap_or(size.y - self.footnote_size) - self.bottom_size;
        for (placed, frame) in self.bottom_floats {
            float_offset_bottom += placed.clearance;
            let x = placed.align_x.position(size.x - frame.width());
            let y = float_offset_bottom;
            let delta = placed.delta.zip_map(size, Rel::relative_to).to_point();
            float_offset_bottom += frame.height();
            output.push_frame(Point::new(x, y) + delta, frame);
        }

        let mut footnote_offset_bottom = size.y - self.footnote_size;
        if let Some(frame) = self.footnote_separator {
            footnote_offset_bottom += config.footnote.clearance;
            let y = footnote_offset_bottom;
            footnote_offset_bottom += frame.height();
            output.push_frame(Point::with_y(y), frame);
        }
        for frame in self.footnotes {
            footnote_offset_bottom += config.footnote.gap;
            let y = footnote_offset_bottom;
            footnote_offset_bottom += frame.height();
            output.push_frame(Point::with_y(y), frame);
        }

        output
    }
}

/// Lay out the given collected lines' line numbers to an output frame.
///
/// The numbers are placed either on the left margin (left border of the frame)
/// or on the right margin (right border). Before they are placed, a line number
/// counter reset is inserted if we're in the first column of the page being
/// currently laid out and the user requested for line numbers to be reset at
/// the start of every page.
fn layout_line_numbers(
    engine: &mut Engine,
    config: &Config,
    line_config: &LineNumberConfig,
    locator: Locator,
    column: usize,
    output: &mut Frame,
) -> SourceResult<()> {
    let mut locator = locator.split();

    // Reset page-scoped line numbers if currently at the first column.
    if column == 0 && line_config.scope == LineNumberingScope::Page {
        let reset = layout_line_number_reset(engine, config, &mut locator)?;
        output.push_frame(Point::zero(), reset);
    }

    // Find all line markers.
    let mut lines = find_in_frame::<ParLineMarker>(output);
    if lines.is_empty() {
        return Ok(());
    }

    // Assume the line numbers aren't sorted by height. They must be sorted so
    // we can deduplicate line numbers below based on vertical proximity.
    lines.sort_by_key(|&(y, _)| y);

    // Used for horizontal alignment.
    let mut max_number_width = Abs::zero();

    // This is used to skip lines that are too close together.
    let mut prev_bottom = None;

    // Buffer line number frames so we can align them horizontally later before
    // placing, based on the width of the largest line number.
    let mut line_numbers = vec![];

    // Layout the lines.
    for &(y, ref marker) in &lines {
        if prev_bottom.is_some_and(|bottom| y < bottom) {
            // Lines are too close together. Display as the same line number.
            continue;
        }

        // Layout the number and record its width in search of the maximum.
        let frame = layout_line_number(engine, config, &mut locator, &marker.numbering)?;

        // Note that this line.y is larger than the previous due to sorting.
        // Therefore, the check at the top of the loop ensures no line numbers
        // will reasonably intersect with each other. We enforce a minimum
        // spacing of 1pt between consecutive line numbers in case a zero-height
        // frame is used.
        prev_bottom = Some(y + frame.height().max(Abs::pt(1.0)));
        max_number_width.set_max(frame.width());
        line_numbers.push((y, marker, frame));
    }

    for (y, marker, frame) in line_numbers {
        // The last column will always place line numbers at the end
        // margin. This should become configurable in the future.
        let margin = {
            let opposite =
                config.columns.count >= 2 && column + 1 == config.columns.count;
            if opposite { OuterHAlignment::End } else { marker.number_margin }
                .resolve(config.shared)
        };

        // Determine how much space to leave between the column and the number.
        let clearance = match marker.number_clearance {
            Smart::Auto => line_config.default_clearance,
            Smart::Custom(rel) => rel.resolve(config.shared),
        };

        // Compute the base X position.
        let x = match margin {
            // Move the number to the left of the left edge (at 0pt) by the maximum
            // width and the clearance.
            FixedAlignment::Start => -max_number_width - clearance,
            // Move the number to the right edge and add clearance.
            FixedAlignment::End => output.width() + clearance,
            // Can't happen due to `OuterHAlignment`.
            FixedAlignment::Center => unreachable!(),
        };

        // Determine how much to shift the number due to its alignment.
        let shift = {
            let align = marker
                .number_align
                .map(|align| align.resolve(config.shared))
                .unwrap_or_else(|| margin.inv());
            align.position(max_number_width - frame.width())
        };

        // Compute the final position of the number and add it to the output.
        let pos = Point::new(x + shift, y);
        output.push_frame(pos, frame);
    }

    Ok(())
}

/// Creates a frame that resets the line number counter.
fn layout_line_number_reset(
    engine: &mut Engine,
    config: &Config,
    locator: &mut SplitLocator,
) -> SourceResult<Frame> {
    let counter = Counter::of(ParLineMarker::ELEM);
    let update = CounterUpdate::Set(CounterState::init(false));
    let content = counter.update(Span::detached(), update);
    crate::layout_frame(
        engine,
        &content,
        locator.next(&()),
        config.shared,
        Region::new(Axes::splat(Abs::zero()), Axes::splat(false)),
    )
}

/// Layout the line number associated with the given line marker.
///
/// Produces a counter update and counter display with counter key
/// `ParLineMarker`. We use `ParLineMarker` as it is an element which is not
/// exposed to the user and we don't want to expose the line number counter at
/// the moment, given that its semantics are inconsistent with that of normal
/// counters (the counter is updated based on height and not on frame order /
/// layer). When we find a solution to this, we should switch to a counter on
/// `ParLine` instead, thus exposing the counter as `counter(par.line)` to the
/// user.
fn layout_line_number(
    engine: &mut Engine,
    config: &Config,
    locator: &mut SplitLocator,
    numbering: &Numbering,
) -> SourceResult<Frame> {
    let counter = Counter::of(ParLineMarker::ELEM);
    let update = CounterUpdate::Step(NonZeroUsize::ONE);
    let numbering = Smart::Custom(numbering.clone());

    // Combine counter update and display into the content we'll layout.
    let content = Content::sequence(vec![
        counter.clone().update(Span::detached(), update),
        CounterDisplayElem::new(counter, numbering, false).pack(),
    ]);
    let content = content.artifact(ArtifactKind::LineNumber);

    // Layout the number.
    let mut frame = crate::layout_frame(
        engine,
        &content,
        locator.next(&()),
        config.shared,
        Region::new(Axes::splat(Abs::inf()), Axes::splat(false)),
    )?;

    // Ensure the baseline of the line number aligns with the line's baseline.
    frame.translate(Point::with_y(-frame.baseline()));

    Ok(frame)
}

/// Collect all matching elements and their vertical positions in the frame.
///
/// On each subframe we encounter, we add that subframe's position to `prev_y`,
/// until we reach a tag, at which point we add the tag's position and finish.
/// That gives us the absolute height of the tag from the start of the root
/// frame.
fn find_in_frame<T: NativeElement>(frame: &Frame) -> Vec<(Abs, Packed<T>)> {
    let mut output = vec![];
    find_in_frame_impl(&mut output, frame, Abs::zero());
    output
}

fn find_in_frame_impl<T: NativeElement>(
    output: &mut Vec<(Abs, Packed<T>)>,
    frame: &Frame,
    y_offset: Abs,
) {
    for (pos, item) in frame.items() {
        let y = y_offset + pos.y;
        match item {
            FrameItem::Group(group) => find_in_frame_impl(output, &group.frame, y),
            FrameItem::Tag(Tag::Start(elem, _)) => {
                if let Some(elem) = elem.to_packed::<T>() {
                    output.push((y, elem.clone()));
                }
            }
            _ => {}
        }
    }
}
