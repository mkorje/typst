mod layouter;
mod lines;
mod repeated;
mod rowspans;

pub use self::layouter::GridLayouter;
pub(crate) use self::layouter::is_empty_frame;

use typst_library::diag::SourceResult;
use typst_library::engine::Engine;
use typst_library::foundations::{Content, NativeElement, Packed, StyleChain};
use typst_library::introspection::{Location, Locator, SplitLocator, Tag, TagFlags};
use typst_library::layout::grid::resolve::Cell;
use typst_library::layout::{
    FrameItem, FrameParent, GridCell, GridElem, Inherit, MultiState, MultiStep, Point,
    Regions,
};
use typst_library::model::{TableCell, TableElem};

use self::layouter::RowPiece;
use self::lines::{
    LineSegment, generate_line_segments, hline_stroke_at_column, vline_stroke_at_row,
};
use self::rowspans::{Rowspan, UnbreakableRowGroup};

/// Layout the part of the cell in the current region, continuing from the state
/// after the previous one, if any.
///
/// The `disambiguator` indicates which instance of this cell this should be
/// layouted as. For normal cells, it is always `0`, but for headers and
/// footers, it indicates the index of the header/footer among all. See the
/// [`Locator`] docs for more details on the concepts behind this.
pub fn layout_cell(
    cell: &Cell,
    engine: &mut Engine,
    locator: Locator,
    styles: StyleChain,
    regions: Regions,
    is_repeated: bool,
    state: Option<&MultiState>,
) -> SourceResult<MultiStep> {
    let state = state.map(MultiState::get::<CellState>);

    // HACK: manually generate tags for table and grid cells. Ideally table and
    // grid cells could just be marked as locatable, but the tags are somehow
    // considered significant for layouting. This hack together with a check in
    // the grid layouter makes the test suite pass.
    let mut locator = locator.split();
    let mut tags = None;
    if state.is_some() {
        // The tags are in the first region.
    } else if let Some(table_cell) = cell.body.to_packed::<TableCell>() {
        let mut table_cell = table_cell.clone();
        table_cell.is_repeated.set(is_repeated);
        tags = Some(generate_tags(table_cell, &mut locator, engine));
    } else if let Some(grid_cell) = cell.body.to_packed::<GridCell>() {
        let mut grid_cell = grid_cell.clone();
        grid_cell.is_repeated.set(is_repeated);
        tags = Some(generate_tags(grid_cell, &mut locator, engine));
    }

    let locator = locator.next(&cell.body.span());
    let mut step = crate::flow::layout_fragment_step(
        engine,
        &cell.body,
        locator,
        styles,
        regions,
        state.map(|state| &state.body),
    )?;

    // Manually insert tags.
    let mut parent = state.and_then(|state| state.parent);
    if let Some((elem, loc, key)) = tags {
        let flags = TagFlags { introspectable: true, tagged: true };
        if step.next.is_none() {
            step.frame
                .prepend(Point::zero(), FrameItem::Tag(Tag::Start(elem, flags)));
            step.frame
                .push(Point::zero(), FrameItem::Tag(Tag::End(loc, key, flags)));
        } else {
            // If there is more than one frame, set the logical parent of all
            // frames to the cell, which converts them to group frames. Then
            // prepend the start and end tags containing no content. The first
            // frame is also a logical child to guarantee correct ordering
            // in the introspector, since logical children are currently
            // inserted immediately after the start tag of the parent element
            // preceding any content within the parent element's tags.
            parent = Some(loc);
            step.frame.set_parent(FrameParent::new(loc, Inherit::Yes));
            step.frame.prepend_multiple([
                (Point::zero(), FrameItem::Tag(Tag::Start(elem, flags))),
                (Point::zero(), FrameItem::Tag(Tag::End(loc, key, flags))),
            ]);
        }
    } else if let Some(loc) = parent {
        step.frame.set_parent(FrameParent::new(loc, Inherit::Yes));
    }

    step.next = step.next.map(|body| MultiState::new(CellState { body, parent }));
    Ok(step)
}

/// Where a cell continues after a region.
#[derive(Hash)]
struct CellState {
    /// Where the cell's body continues.
    body: MultiState,
    /// The logical parent of the cell's frames.
    parent: Option<Location>,
}

fn generate_tags<T: NativeElement>(
    mut cell: Packed<T>,
    locator: &mut SplitLocator,
    engine: &mut Engine,
) -> (Content, Location, u128) {
    let key = typst_utils::hash128(&cell);
    let loc = locator.next_location(engine, key, cell.span());
    cell.set_location(loc);
    (cell.pack(), loc, key)
}

/// Layout the grid, one region at a time.
#[typst_macros::time(span = elem.span())]
pub fn layout_grid(
    elem: &Packed<GridElem>,
    engine: &mut Engine,
    locator: Locator,
    styles: StyleChain,
    regions: Regions,
    state: Option<&MultiState>,
) -> SourceResult<MultiStep> {
    let grid = elem.grid.as_ref().unwrap();
    let state = state.map(MultiState::get);
    GridLayouter::new(grid, regions, locator, styles, elem.span(), state).layout(engine)
}

/// Layout the table, one region at a time.
#[typst_macros::time(span = elem.span())]
pub fn layout_table(
    elem: &Packed<TableElem>,
    engine: &mut Engine,
    locator: Locator,
    styles: StyleChain,
    regions: Regions,
    state: Option<&MultiState>,
) -> SourceResult<MultiStep> {
    let grid = elem.grid.as_ref().unwrap();
    let state = state.map(MultiState::get);
    GridLayouter::new(grid, regions, locator, styles, elem.span(), state).layout(engine)
}
