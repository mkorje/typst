use ecow::EcoVec;
use typst_library::diag::{SourceDiagnostic, SourceResult};
use typst_library::introspection::{Location, Tag};
use typst_library::layout::{
    Abs, Axes, FixedAlignment, Fr, Frame, FrameItem, PlacementScope, Point, Region,
    Regions, Rel, Size,
};
use typst_utils::Numeric;

use super::compose::{Composer, InsertionStop, Migration, Origin, RelayoutStop};
use super::{
    BlockStep, Child, Choice, LineChild, MultiChild, MultiSpill, Outcome, PlacedChild,
    SingleChild, Work, cost,
};

/// A control flow event during distribution.
enum Stop {
    /// Indicates that the current subregion should be finished.
    Finish(Finish),
    /// Indicates that the given scope should be relayouted.
    Relayout(PlacementScope),
    /// A fatal error.
    Error(EcoVec<SourceDiagnostic>),
}

/// The reason why the current region should finish.
enum Finish {
    /// A lack of space.
    Soft,
    /// An explicit break.
    Forced,
}

impl<R> From<InsertionStop<R, ()>> for Stop
where
    R: Into<PlacementScope>,
{
    fn from(stop: InsertionStop<R, ()>) -> Self {
        match stop {
            InsertionStop::Relayout(r) => Self::Relayout(r.into()),
            InsertionStop::MigrateOrigin(()) => Self::Finish(Finish::Soft),
            InsertionStop::Error(error) => Self::Error(error),
        }
    }
}

impl From<EcoVec<SourceDiagnostic>> for Stop {
    fn from(error: EcoVec<SourceDiagnostic>) -> Self {
        Self::Error(error)
    }
}

/// Distributes as many children as fit from `composer.work` into the first
/// region and returns the resulting frame and the height actually used
/// by the inner contents (for column balancing).
pub fn distribute(
    composer: &mut Composer,
    regions: Regions,
    balancing_target: Option<Abs>,
) -> Result<(Frame, Abs), RelayoutStop> {
    let mut distributor = Distributor {
        composer,
        regions,
        items: vec![],
        used: Size::zero(),
        target: balancing_target,
        sticky: None,
        stickable: None,
        last: None,
        outcome: Outcome::default(),
    };
    let init = distributor.snapshot();
    let forced = match distributor.run() {
        Ok(()) => distributor.composer.work.done(),
        Err(Stop::Finish(finish)) => matches!(finish, Finish::Forced),
        Err(Stop::Relayout(scope)) => return Err(RelayoutStop::Relayout(scope)),
        Err(Stop::Error(error)) => return Err(RelayoutStop::Error(error)),
    };
    let region = Region::new(regions.size, regions.expand);
    distributor.finalize(region, init, forced)
}

/// State for distribution.
///
/// See [Composer] regarding lifetimes.
struct Distributor<'a, 'x, 'y, 'z> {
    /// The composer that is used to handle insertions.
    composer: &'z mut Composer<'a, 'x, 'y>,
    /// Regions which are continuously shrunk as new items are added.
    regions: Regions<'z>,
    /// Already laid out items, not yet aligned.
    items: Vec<Item<'a>>,
    /// Size used by laid out items.
    used: Size,
    /// The target height for column balancing.
    target: Option<Abs>,
    /// A snapshot which can be restored to migrate a suffix of sticky blocks to
    /// the next region.
    sticky: Option<DistributionSnapshot>,
    /// Whether the current group of consecutive sticky blocks are still sticky
    /// and may migrate with the attached frame. This is `None` while we aren't
    /// processing sticky blocks. On the first sticky block, this will become
    /// `Some(true)` if migrating sticky blocks as usual would make a
    /// difference - this is given by `regions.may_progress()`. Otherwise, it
    /// is set to `Some(false)`, which is usually the case when the first
    /// sticky block in the group is at the very top of the page (then,
    /// migrating it would just lead us back to the top of the page, leading
    /// to an infinite loop). In that case, all sticky blocks of the group are
    /// also disabled, until this is reset to `None` on the first non-sticky
    /// frame we find.
    ///
    /// While this behavior of disabling stickiness of sticky blocks at the
    /// very top of the page may seem non-ideal, it is only problematic (that
    /// is, may lead to orphaned sticky blocks / headings) if the combination
    /// of 'sticky blocks + attached frame' doesn't fit in one page, in which
    /// case there is nothing Typst can do to improve the situation, as sticky
    /// blocks are supposed to always be in the same page as the subsequent
    /// frame, but that is impossible in that case, which is thus pathological.
    stickable: Option<bool>,
    /// The index of the last in-flow child laid out into the region, except for
    /// blocks that continue from the previous one.
    last: Option<usize>,
    /// What the region's breaks cost and the choices made in it.
    outcome: Outcome,
}

/// A snapshot of the distribution state.
struct DistributionSnapshot {
    work: Work,
    items: usize,
    used: Size,
    outcome: Outcome,
}

/// A laid out item in a distribution.
enum Item<'a> {
    /// An introspection tag.
    Tag(&'a Tag),
    /// Absolute spacing and its weakness level.
    Abs(Abs, u8),
    /// Fractional spacing or a fractional block.
    Fr(Fr, u8, Option<&'a SingleChild>),
    /// A frame for a laid out line or block.
    Frame(Frame, Axes<FixedAlignment>),
    /// A frame for an absolutely (not floatingly) placed child.
    Placed(Frame, &'a PlacedChild),
}

impl Item<'_> {
    /// Whether this item should be migrated to the next region if the region
    /// consists solely of such items.
    fn migratable(&self) -> bool {
        match self {
            Self::Tag(_) => true,
            Self::Frame(frame, _) => {
                frame.size().is_zero()
                    && frame.items().all(|(_, item)| {
                        matches!(item, FrameItem::Link(_, _) | FrameItem::Tag(_))
                    })
            }
            Self::Placed(_, placed) => !placed.float,
            _ => false,
        }
    }
}

impl<'a> Distributor<'a, '_, '_, '_> {
    /// Distributes content into the region.
    fn run(&mut self) -> Result<(), Stop> {
        // First, handle spill of a breakable block.
        if let Some(spill) = self.composer.work.spill.take() {
            self.multi_spill(spill)?;
        }

        // If spill are taken care of, process children until no space is left
        // or no children are left.
        let children = self.composer.cx.children;
        while let Some(index) = self.composer.work.head() {
            if self.composer.revised(Choice::CutBefore(index)) {
                return Err(Stop::Finish(Finish::Soft));
            }
            self.child(&children[index], index)?;
            self.composer.work.advance();
        }

        Ok(())
    }

    /// Processes a single child.
    ///
    /// - Returns `Ok(())` if the child was successfully processed.
    /// - Returns `Err(Stop::Finish(_))` if a region break should be triggered.
    /// - Returns `Err(Stop::Relayout(_))` if the region needs to be relayouted
    ///   due to an insertion (float/footnote).
    /// - Returns `Err(Stop::Error(_))` if there was a fatal error.
    fn child(&mut self, child: &'a Child, index: usize) -> Result<(), Stop> {
        match child {
            Child::Tag(_) => self.tag(index),
            Child::Rel(amount, weakness) => self.rel(*amount, *weakness),
            Child::Fr(fr, weakness) => self.fr(*fr, *weakness),
            Child::Line(line) => self.line(line)?,
            Child::Single(single) => self.single(single)?,
            Child::Multi(multi) => self.multi(multi, index)?,
            Child::Placed(placed) => self.placed(placed, index)?,
            Child::Flush => self.flush()?,
            Child::Break(weak) => self.break_(*weak)?,
        }
        Ok(())
    }

    /// Processes a tag.
    fn tag(&mut self, index: usize) {
        self.composer.work.tags.push(index);
    }

    /// Generate items for pending tags.
    fn flush_tags(&mut self) {
        if !self.composer.work.tags.is_empty() {
            let children = self.composer.cx.children;
            let tags = &mut self.composer.work.tags;
            self.items.extend(tags.iter().map(|&i| match &children[i] {
                Child::Tag(tag) => Item::Tag(tag),
                _ => unreachable!("child is not a tag"),
            }));
            tags.clear();
        }
    }

    /// Mark the amount of height used and reduce the region height accordingly.
    fn use_height(&mut self, amount: Abs) {
        self.regions.size.y -= amount;
        self.used.y += amount;
    }

    /// Processes relative spacing.
    fn rel(&mut self, amount: Rel<Abs>, weakness: u8) {
        let amount = amount.relative_to(self.regions.base().y);
        if weakness > 0 && !self.keep_weak_rel_spacing(amount, weakness) {
            return;
        }

        self.use_height(amount);
        self.items.push(Item::Abs(amount, weakness));
    }

    /// Processes fractional spacing.
    fn fr(&mut self, fr: Fr, weakness: u8) {
        if weakness > 0 && !self.keep_weak_fr_spacing(fr, weakness) {
            return;
        }

        // If we decided to keep the fr spacing, it's safe to trim previous
        // spacing as no stronger fr spacing can exist.
        self.trim_spacing();

        self.items.push(Item::Fr(fr, weakness, None));
    }

    /// Decides whether to keep weak spacing based on previous items. If there
    /// is a preceding weak spacing, it might be patched in place.
    fn keep_weak_rel_spacing(&mut self, amount: Abs, weakness: u8) -> bool {
        for item in self.items.iter_mut().rev() {
            match *item {
                // When previous weak relative spacing exists that's at most as
                // weak, we reuse the old item, set it to the maximum of both,
                // and discard the new item.
                Item::Abs(prev_amount, prev_weakness @ 1..) => {
                    if weakness <= prev_weakness
                        && (weakness < prev_weakness || amount > prev_amount)
                    {
                        *item = Item::Abs(amount, weakness);
                        self.use_height(amount - prev_amount);
                    }
                    return false;
                }
                // These are "peeked beyond" for spacing collapsing purposes.
                Item::Tag(_) | Item::Abs(_, 0) | Item::Placed(..) => {}
                // Any kind of fractional spacing destructs weak relative
                // spacing.
                Item::Fr(.., None) => return false,
                // These naturally support the spacing.
                Item::Frame(..) | Item::Fr(.., Some(_)) => return true,
            }
        }
        false
    }

    /// Decides whether to keep weak fractional spacing based on previous items.
    /// If there is a preceding weak spacing, it might be patched in place.
    fn keep_weak_fr_spacing(&mut self, fr: Fr, weakness: u8) -> bool {
        for item in self.items.iter_mut().rev() {
            match *item {
                // When previous weak fr spacing exists that's at most as weak,
                // we reuse the old item, set it to the maximum of both, and
                // discard the new item.
                Item::Fr(prev_fr, prev_weakness @ 1.., None) => {
                    if weakness <= prev_weakness
                        && (weakness < prev_weakness || fr > prev_fr)
                    {
                        *item = Item::Fr(fr, weakness, None);
                    }
                    return false;
                }
                // These are "peeked beyond" for spacing collapsing purposes.
                // Weak absolute spacing, in particular, will be trimmed once
                // we push the fractional spacing.
                Item::Tag(_) | Item::Abs(..) | Item::Placed(..) => {}
                // For weak + strong fr spacing, we keep both, same as for
                // weak + strong rel spacing.
                Item::Fr(.., None) => return true,
                // These naturally support the spacing.
                Item::Frame(..) | Item::Fr(.., Some(_)) => return true,
            }
        }
        false
    }

    /// Trims trailing weak spacing from the items.
    fn trim_spacing(&mut self) {
        for (i, item) in self.items.iter().enumerate().rev() {
            match *item {
                Item::Abs(amount, 1..) => {
                    self.use_height(-amount);
                    self.items.remove(i);
                    break;
                }
                Item::Fr(_, 1.., None) => {
                    self.items.remove(i);
                    break;
                }
                Item::Tag(_) | Item::Abs(..) | Item::Placed(..) => {}
                Item::Frame(..) | Item::Fr(..) => break,
            }
        }
    }

    /// The amount of trailing weak spacing.
    fn weak_spacing(&mut self) -> Abs {
        for item in self.items.iter().rev() {
            match *item {
                Item::Abs(amount, 1..) => return amount,
                Item::Tag(_) | Item::Abs(..) | Item::Placed(..) => {}
                Item::Frame(..) | Item::Fr(..) => break,
            }
        }
        Abs::zero()
    }

    /// Whether the amount fits into the remaining region, taking into account
    /// column balancing limits.
    pub fn fits(&self, amount: Abs) -> bool {
        self.regions.size.y.fits(amount)
            && self
                .target
                // Add elements as long as the balancing target is not reached. By not including
                // the amount itself here, we avoid protruding items to cumulate in the last column.
                .is_none_or(|target| target.fits(self.used.y))
    }

    /// Whether the amount fits into the next region.
    fn fits_next(&self, amount: Abs) -> bool {
        self.regions.iter().nth(1).is_some_and(|region| region.y.fits(amount))
    }

    /// Processes a line of a paragraph.
    fn line(&mut self, line: &'a LineChild) -> Result<(), Stop> {
        // If the line doesn't fit and a followup region may improve things,
        // finish the region.
        if !self.fits(line.frame.height()) && self.regions.may_progress() {
            return Err(Stop::Finish(Finish::Soft));
        }

        // If the line's need, which includes its own height and that of
        // following lines grouped by widow/orphan prevention, does not fit into
        // the current region, but does fit into the next region, finish the
        // region.
        if !self.fits(line.need) && self.fits_next(line.need) {
            let choice = Choice::NeedBreak(self.composer.work.cursor);
            if !self.composer.revised(choice) {
                self.choose(choice);
                return Err(Stop::Finish(Finish::Soft));
            }
        }

        self.frame(line.frame.clone(), line.align, false, Origin::Atomic, line.need)
    }

    /// Processes an unbreakable block.
    fn single(&mut self, single: &'a SingleChild) -> Result<(), Stop> {
        // Lay out the block.
        let frame = single.layout(
            self.composer.engine,
            self.composer.cx,
            Region::new(self.regions.base(), self.regions.expand),
        )?;

        // Handle fractionally sized blocks.
        if let Some(fr) = single.fr {
            self.composer.footnotes(
                &self.regions,
                &frame,
                Abs::zero(),
                Origin::Atomic,
                Migration::ALLOW,
            )?;
            self.flush_tags();
            self.items.push(Item::Fr(fr, 0, Some(single)));
            return Ok(());
        }

        // If the block doesn't fit and a followup region may improve things,
        // finish the region.
        if !self.fits(frame.height()) && self.regions.may_progress() {
            return Err(Stop::Finish(Finish::Soft));
        }

        let need = frame.height();
        self.frame(frame, single.align, single.sticky, Origin::Atomic, need)
    }

    /// Processes a breakable block.
    fn multi(&mut self, multi: &'a MultiChild, index: usize) -> Result<(), Stop> {
        let mut pod = self.regions;

        // For column balancing, reduce the region size for layout.
        if let Some(lim) = self.target {
            let remaining = lim - self.used.y;
            pod.size.y.set_min(remaining);
        }

        // Skip directly if the region is already (over)full. `line` and
        // `single` implicitly do this through their `fits` checks.
        if pod.is_full() {
            return Err(Stop::Finish(Finish::Soft));
        }

        // Lay out the block.
        let (step, cuts) = self.breakable(multi, index, pod, None)?;
        if step.frame.is_empty() && step.orphan && self.regions.may_progress() {
            // If the first frame is empty, but there are non-empty frames in
            // the spill, the whole child should be put in the next region to
            // avoid any invisible orphans at the end of this region.
            return Err(Stop::Finish(Finish::Soft));
        }

        let need = step.frame.height();
        let origin = Origin::Breakable(index);
        self.frame(step.frame, multi.align, multi.sticky, origin, need)?;
        self.outcome.cost += step.cost;

        // If the block didn't fully fit into the current region, save it into
        // the `spill` and finish the region.
        if let Some(state) = step.next {
            self.composer.work.spill = Some(MultiSpill { index, state, cuts });
            self.composer.work.advance();
            return Err(Stop::Finish(Finish::Soft));
        }

        Ok(())
    }

    /// Processes spillover from a breakable block.
    fn multi_spill(&mut self, spill: MultiSpill) -> Result<(), Stop> {
        let mut pod = self.regions;

        // For column balancing, reduce the region size for layout.
        if let Some(lim) = self.target {
            let remaining = lim - self.used.y;
            pod.size.y.set_min(remaining);
        }

        // Skip directly if the region is already (over)full.
        if pod.is_full() {
            self.composer.work.spill = Some(spill);
            return Err(Stop::Finish(Finish::Soft));
        }

        // Lay out the spilled remains.
        let index = spill.index;
        let Child::Multi(multi) = &self.composer.cx.children[index] else {
            unreachable!("child is not a breakable block");
        };
        let (step, cuts) = self.breakable(multi, index, pod, Some(&spill))?;

        // If nothing of the block ends up in this region, it moves on as a
        // whole, without leaving its decoration behind.
        if step.vacant && step.next.is_some() && self.regions.may_progress() {
            self.composer.work.spill = Some(spill);
            return Err(Stop::Finish(Finish::Soft));
        }

        let need = step.frame.height();
        self.frame(step.frame, multi.align, false, Origin::Breakable(index), need)?;
        self.outcome.cost += step.cost;
        self.last = None;

        // If there's still more, save it into the `spill` and finish the
        // region.
        if let Some(state) = step.next {
            self.composer.work.spill = Some(MultiSpill { index, state, cuts });
            return Err(Stop::Finish(Finish::Soft));
        }

        Ok(())
    }

    /// Lays out a breakable block into the region, continuing its `spill`, if
    /// any. Also returns the [cuts](MultiSpill::cuts) of what remains of it.
    fn breakable(
        &mut self,
        multi: &MultiChild,
        index: usize,
        pod: Regions,
        spill: Option<&MultiSpill>,
    ) -> SourceResult<(BlockStep, EcoVec<Location>)> {
        let cx = self.composer.cx;
        let state = spill.map(|spill| &spill.state);
        let mut cuts = spill.map(|spill| spill.cuts.clone()).unwrap_or_default();
        let mut shorter = pod;

        if let Some((cut, choices)) = self.composer.cut_of(index) {
            // The block should break before a footnote reference. It does so
            // unless that loses the references before it, or nothing of the
            // block would then be left in the region, although moving on
            // doesn't help.
            shorter.size.y.set_min(cut.height);

            // The block finds more space in the next region than it now has
            // here, so it may move on as a whole. If this is a whole region
            // already, that can happen over and over. So if it already broke
            // before the reference in one, the next region is said to be no
            // larger, which makes it place something.
            let whole = !self.regions.may_progress();
            if whole && cuts.contains(&cut.note) {
                shorter.backlog = &[];
                shorter.last = shorter.last.map(|_| shorter.size.y);
            }

            let (step, sink) = self
                .composer
                .engine
                .isolate(|engine| multi.layout(engine, cx, shorter, state));
            let step = step?;
            if cut.keeps(&step.frame) && (!whole || !step.empty) {
                self.composer.engine.commit(sink);
                choices.into_iter().for_each(|choice| self.choose(choice));
                if whole {
                    cuts.push(cut.note);
                }
                return Ok((step, cuts));
            }
        } else if self.composer.revised(Choice::CutInside(index)) {
            // The block should break earlier. Lay it out with a little less
            // height than its last line took, unless it then doesn't break or
            // holds nothing in this region.
            let (full, _) = self
                .composer
                .engine
                .isolate(|engine| multi.layout(engine, cx, pod, state));
            shorter.size.y.set_min(full?.frame.height() - Abs::pt(0.5));
            let step = multi.layout(self.composer.engine, cx, shorter, state)?;
            if step.next.is_some() && !step.frame.is_empty() {
                return Ok((step, cuts));
            }
        }

        let step = multi.layout(self.composer.engine, cx, pod, state)?;
        Ok((step, cuts))
    }

    /// Processes an in-flow frame, generated from a line or block. The
    /// `origin` determines what happens to the frame if a footnote entry
    /// doesn't fit with its reference in it. The `need` is the space that the
    /// frame needs in the region together with what must stay with it (for
    /// lines, see [`LineChild::need`]), which its footnote entries leave free
    /// unless the frame is breakable.
    fn frame(
        &mut self,
        frame: Frame,
        align: Axes<FixedAlignment>,
        sticky: bool,
        origin: Origin,
        need: Abs,
    ) -> Result<(), Stop> {
        // If the frame is sticky and we haven't remembered a preceding sticky
        // element, make a checkpoint which we can restore should we end on
        // this sticky element.
        //
        // The first sticky block within consecutive sticky blocks determines
        // whether this group of sticky blocks has stickiness disabled or not.
        //
        // The criteria used here is: if migrating this group of sticky blocks
        // together with the "attached" block can't improve the lack of space,
        // since we're at the start of the region, then we don't do so, and
        // stickiness is disabled (at least, for this region). Otherwise,
        // migration is allowed.
        //
        // Note that, since the whole region is checked, this ensures sticky
        // blocks at the top of a block - but not necessarily of the page - can
        // still be migrated.
        if sticky
            && self.sticky.is_none()
            && *self.stickable.get_or_insert_with(|| self.regions.may_progress())
        {
            self.sticky = Some(self.snapshot());
        }

        // Handle footnotes.
        //
        // This must happen before we forget a previous sticky snapshot below.
        // If a non-sticky frame's footnote doesn't fit, the frame and any
        // preceding sticky blocks attached to it need to migrate to the next
        // region together. Resetting the sticky state first would then strand
        // those sticky blocks in this region.
        self.composer
            .footnotes(&self.regions, &frame, need, origin, Migration::ALLOW)?;

        if !sticky && !frame.is_empty() {
            // If the frame isn't sticky, we can forget a previous snapshot. We
            // interrupt a group of sticky blocks, if there was one, so we reset
            // the saved stickable check for the next group of sticky blocks.
            self.sticky = None;
            self.stickable = None;
        }

        if !frame.is_empty() {
            self.last = Some(self.composer.work.cursor);
        }

        // Push an item for the frame.
        self.use_height(frame.height());
        self.used.x.set_max(frame.width());
        self.flush_tags();
        self.items.push(Item::Frame(frame, align));
        Ok(())
    }

    /// Processes an absolutely or floatingly placed child.
    fn placed(&mut self, placed: &'a PlacedChild, index: usize) -> Result<(), Stop> {
        if placed.float {
            // If the element is floatingly placed, let the composer handle it.
            // It might require relayout because the area available for
            // distribution shrinks. We make the spacing occupied by weak
            // spacing temporarily available again because it can collapse if it
            // ends up at a break due to the float.
            let weak_spacing = self.weak_spacing();
            self.use_height(-weak_spacing);
            self.composer.float(
                index,
                &self.regions,
                self.has_frame(),
                Migration::ALLOW,
            )?;
            self.use_height(weak_spacing);
        } else {
            let frame = placed.layout(
                self.composer.engine,
                self.composer.cx,
                self.regions.base(),
            )?;
            self.composer.footnotes(
                &self.regions,
                &frame,
                Abs::zero(),
                Origin::Placed,
                Migration::ALLOW,
            )?;
            self.flush_tags();
            self.items.push(Item::Placed(frame, placed));
        }
        Ok(())
    }

    /// Processes a float flush.
    fn flush(&mut self) -> Result<(), Stop> {
        // If there are still pending floats, finish the region instead of
        // adding more content to it.
        if !self.composer.work.floats.is_empty() {
            return Err(Stop::Finish(Finish::Soft));
        }
        Ok(())
    }

    /// Processes a column break.
    fn break_(&mut self, weak: bool) -> Result<(), Stop> {
        // If there is a region to break into, break into it.
        if (!weak || !self.items.is_empty())
            && (!self.regions.backlog.is_empty() || self.regions.last.is_some())
        {
            self.composer.work.advance();
            return Err(Stop::Finish(Finish::Forced));
        }
        Ok(())
    }

    /// Decides how a region that doesn't end the flow ends: whether a sticky
    /// group at its end migrates to the next region, what the break costs, and
    /// how it could break earlier.
    fn decide(&mut self) {
        let children = self.composer.cx.children;
        let rest = &children[self.composer.work.cursor..];

        // Whether in-flow content follows in the flow.
        let follows = rest.iter().any(|child| {
            matches!(child, Child::Line(_) | Child::Single(_) | Child::Multi(_))
        });

        // Whether the last child is a block that continues in the next region.
        let spill = self.composer.work.spill.as_ref().map(|spill| spill.index);
        let continues = spill.is_some() && spill == self.last;

        // If we ended on a sticky block, but are not yet at the end of the
        // flow, restore the saved checkpoint to move the sticky suffix to the
        // next region. A block that continues there without anything following
        // it has nothing to stick to, so it stays.
        if let Some(snapshot) = self.sticky.take()
            && (follows || !continues)
        {
            let choice = Choice::Migrate(snapshot.work.cursor);
            if !self.composer.revised(choice) {
                self.restore(snapshot);
                self.choose(choice);
                return;
            }
        }

        let Some(last) = self.last else { return };

        // Breaking before a line of a paragraph may leave a widow or orphan.
        if let Some(Child::Line(line)) = rest.first() {
            self.outcome.cost.penalty += line.penalty;
        }

        // Sticky blocks at the end of the region don't stick to what follows
        // them, or the last one is split.
        if self.stickable.is_some() && follows {
            self.outcome.cost.penalty +=
                if continues { cost::STICKY_SPLIT } else { cost::STICKY };
        }

        // If the break violates a preference, the region could break earlier:
        // inside of the breakable block that ended here, or before the last
        // line if the region holds more. Moving the line on only helps if it
        // fits into the next region with the lines that belong to it.
        // Otherwise, the break would cost just as much there, which can't be
        // seen from here.
        if self.outcome.cost.penalty > 0.0 {
            let holds_more =
                |item: &Item| matches!(item, Item::Frame(frame, _) if !frame.is_empty());
            match &children[last] {
                Child::Line(line)
                    if self.fits_next(line.need)
                        && self.items.iter().filter(|item| holds_more(item)).count()
                            > 1 =>
                {
                    self.choose(Choice::CutBefore(last));
                }
                Child::Multi(_) if !continues => self.choose(Choice::CutInside(last)),
                _ => {}
            }
        }
    }

    /// Records a choice made in the region.
    fn choose(&mut self, choice: Choice) {
        self.outcome.choices.push((self.composer.column, choice));
    }

    /// Arranges the produced items into an output frame.
    ///
    /// This performs alignment and resolves fractional spacing and blocks.
    fn finalize(
        mut self,
        region: Region,
        init: DistributionSnapshot,
        forced: bool,
    ) -> Result<(Frame, Abs), RelayoutStop> {
        // Whether the region ends at a break that may cost something: not at
        // the end of the flow or at an explicit break.
        let mut open = false;
        if forced {
            // If this is the very end of the flow, flush pending tags.
            self.flush_tags();
        } else if !self.items.is_empty() && self.items.iter().all(Item::migratable) {
            // Restore the initial state of all items are migratable.
            self.restore(init);
        } else {
            self.decide();
            open = true;
        }

        self.trim_spacing();

        let used_height_without_fr = self.used.y;

        // Determine the sum of fractionals.
        let mut frs = Fr::zero();
        let mut has_fr_child = false;
        for item in &self.items {
            if let Item::Fr(v, _, child) = item {
                frs += *v;
                has_fr_child |= child.is_some();
            }
        }

        // When we have fractional spacing, occupy the remaining space with it.
        let mut fr_space = Abs::zero();
        if !frs.is_zero() && region.size.y.is_finite() {
            fr_space = region.size.y - self.used.y;
            self.used.y = region.size.y;
        }

        // Lay out fractionally sized blocks.
        let mut fr_frames = vec![];
        if has_fr_child {
            for item in &self.items {
                let Item::Fr(v, _, Some(single)) = item else { continue };
                let length = v.share(frs, fr_space);
                let pod = Region::new(Size::new(region.size.x, length), region.expand);
                let frame = single.layout(self.composer.engine, self.composer.cx, pod)?;
                self.used.x.set_max(frame.width());
                fr_frames.push(frame);
            }
        }

        // Also consider the width of insertions for alignment.
        if !region.expand.x {
            self.used.x.set_max(self.composer.insertion_width());
        }

        // Determine the region's size.
        let size = region.expand.select(region.size, self.used.min(region.size));
        let free = size.y - self.used.y;

        let mut output = Frame::soft(size);
        let mut ruler = FixedAlignment::Start;
        let mut offset = Abs::zero();
        let mut fr_frames = fr_frames.into_iter();

        // Position all items.
        let mut baseline_set = false;
        for item in self.items {
            match item {
                Item::Tag(tag) => {
                    let y = offset + ruler.position(free);
                    let pos = Point::with_y(y);
                    output.push(pos, FrameItem::Tag(tag.clone()));
                }
                Item::Abs(v, _) => {
                    offset += v;
                }
                Item::Fr(v, _, single) => {
                    let length = v.share(frs, fr_space);
                    if let Some(single) = single {
                        let frame = fr_frames.next().unwrap();
                        let x = single.align.x.position(size.x - frame.width());
                        let pos = Point::new(x, offset);
                        output.push_frame(pos, frame);
                    }
                    offset += length;
                }
                Item::Frame(frame, align) => {
                    ruler = ruler.max(align.y);

                    let x = align.x.position(size.x - frame.width());
                    let y = offset + ruler.position(free);
                    let pos = Point::new(x, y);
                    offset += frame.height();

                    // The baseline of the whole region will be the set to the
                    // baseline of the first in-flow frame. For example, of the
                    // first paragraph, if there is more than one. But also,
                    // inside the paragraph itself, this will be the first line
                    // (since each line is laid out as a separate frame).
                    if !baseline_set {
                        if frame.has_baseline() {
                            output.set_baseline(y + frame.baseline());
                        }
                        baseline_set = true;
                    }

                    output.push_frame(pos, frame);
                }
                Item::Placed(frame, placed) => {
                    let x = placed.align_x.position(size.x - frame.width());
                    let y = match placed.align_y.unwrap_or_default() {
                        Some(align) => align.position(size.y - frame.height()),
                        _ => offset + ruler.position(free),
                    };

                    let pos = Point::new(x, y)
                        + placed.delta.zip_map(size, Rel::relative_to).to_point();

                    output.push_frame(pos, frame);
                }
            }
        }

        // An open region costs the cube of the fraction of its height that is
        // left unused. If a breakable child continues in the next region, the
        // child measures the unused space at the end of the region instead,
        // so that it is counted once, whether the child's frame fills the
        // region or not.
        if open && self.composer.work.spill.is_none() {
            let unused = region.size.y - self.used.y;
            self.outcome.cost.soft += super::underfull(unused, self.regions.full);
        }
        self.composer.outcome.cost += self.outcome.cost;
        self.composer.outcome.choices.extend(self.outcome.choices);

        Ok((output, used_height_without_fr))
    }

    /// Whether we already distributed an in-flow frame into this region.
    fn has_frame(&self) -> bool {
        self.items.iter().any(|item| matches!(item, Item::Frame(..)))
    }

    /// Create a snapshot of the work and items.
    fn snapshot(&self) -> DistributionSnapshot {
        DistributionSnapshot {
            work: self.composer.work.clone(),
            items: self.items.len(),
            used: self.used,
            outcome: self.outcome.clone(),
        }
    }

    /// Restore a snapshot of the work and items.
    fn restore(&mut self, snapshot: DistributionSnapshot) {
        *self.composer.work = snapshot.work;
        self.items.truncate(snapshot.items);
        self.used = snapshot.used;
        self.outcome = snapshot.outcome;
    }
}
