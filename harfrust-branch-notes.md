# `harfrust` branch notes

State as of 2026-12-07 (branch at `ba1ea95d3`). The branch replaces ttf-parser + rustybuzz with
read-fonts 0.47 + harfrust 0.16. Scratch files referred to below live in `~/.cache/typst-lm/`.

Contents:
1. Test suite
2. Open bugs (with GitHub issues and upstream status)
3. Dependency bump: which open issues it fixes
4. Comparison with resvg and krilla
5. Other implementations to use as references
6. Moving glyph resolution into fontations

## 1. Test suite

**All pass** with the uncommitted 2.1 port and updated references (`cargo testit`: 3901 passed).
The port fixes `text-colr-svg-glyphs-different-size` and `text-font-covers-riffle` (PNG + SVG):
🖥's shadow is now composited `SrcIn` like in the PDF. Before the port these two failed. Four
other PNGs change only at anti-aliased edges (at most 19/255): `shaping-emoji-basic`,
`shaping-font-fallback`, `issue-8372-stretched-glyphs`, `text-edge-bounds-color-glyphs`.

## 2. Open bugs

| # | Bug | Since | GitHub issue | Fixed upstream? |
|---|---|---|---|---|
| 2.1 | `SrcIn`/`DestIn` composites painted as `normal` | regression | none | **fixed (uncommitted)**: minimal krilla port |
| 2.2 | Unclipped COLR fills dropped | `main` also wrong | none | partly: glyph now invalid like in krilla, but draws tofu instead of falling back (2.11) |
| 2.3 | Radial gradients with a negative radius | regression | none | no (read-fonts, resvg, krilla all pass it through) |
| 2.4 | Pad gradients with all stops at one offset have no extent | regression | none | read-fonts bug; fix in open PR googlefonts/fontations#2481 |
| 2.5 | Bitmap glyph placement | pre-existing | none | resvg and krilla place correctly |
| 2.6 | Grapheme cluster split across fonts | pre-existing (checked) | #6707; same cause #6156, #8489 | no |
| 2.7 | Glyph-kind priority and COLR failure fallback | pre-existing | none | resvg and krilla use COLR > SVG > bitmap; krilla falls back |
| 2.8 | SVG-table glyphs (viewport, `currentColor`, multi-glyph documents) | pre-existing | #6289, #4973 | krilla handles all three |
| 2.9 | GSUB feature checks ignore script/language and FeatureVariations | pre-existing | #8964 (script/language part) | no helper in read-fonts |
| 2.10 | SVG-table glyphs measured with the fallback outline | pre-existing | #8074 (comment) | no; read-fonts has no `SVG ` extents source (fix planned) |
| 2.11 | Known issues of the minimal krilla port (empty clip, unbalanced pops, fringes, …) | port | none | most also in krilla; fixed in the earlier full port and in `../glyph-scene` |

PNG and SVG export draw colour glyphs with typst's `crates/typst-library/src/text/font/color.rs`;
PDF export draws them with krilla. So where krilla is right, PDF output is already correct.

### 2.1 `SrcIn`/`DestIn` composites painted as `normal` (regression; visible) — FIXED, uncommitted

**Status:** minimal port of krilla's `ColrBuilder` into `color.rs` (uncommitted; HEAD's file is
backed up in `~/.cache/typst-lm/colrport/color.rs.orig`, the result in
`~/.cache/typst-lm/krillamin/color.rs.krilla-min`). Everything else in `color.rs` is kept as at HEAD
(glyph priority, `should_outline`, bitmaps, SVG glyphs, palette fallback, black context colour).
- `ColrBuilder` (a `PaintSink`) records `Instruction`s like krilla: `Layer(mode, …)`,
  `Composite { source, mode, backdrop }` (detected in `pop_layer_with_mode`: a `SrcOver` layer whose
  last child is a layer), and `Filled(fill, clips)` with a copy of all active clip paths. Clip
  paths are SVG path data already transformed into root space (`ColrSink` = `TransformSink<SvgSink>`
  + `TransformSink<ControlBoundsSink>`), so `outline_transform` and `paint_transform` are gone;
  gradients get the current transform as `gradientTransform`. Boundedness rules and errors as in
  krilla; `finish` returns `None` for invalid glyphs. The `fill_glyph` override was dropped.
- `GlyphPainter` interprets the instructions like krilla's `interpret`/`interpret_composite`:
  every clip but the last becomes a `<clipPath>` group and the last clip path is filled (the
  glyph bounds rectangle if there is none). `SrcIn`/`DestIn` use
  `<mask mask-type="alpha" maskUnits="userSpaceOnUse">` over the glyph bounds; `Src`, `Dest`,
  `SrcOver`, `DestOver`, `Clear` as in krilla; blend modes in a `mix-blend-mode` group; all other
  modes source-over.
- Known gaps of this port: see 2.11. The earlier, fuller port (clip-once, exact `Out`/`Atop`,
  fallback, size limits, covering-rectangle margins) is in `~/.cache/typst-lm/colrport/color.rs.v9`.

The original analysis:

- **Where:** `GlyphPainter::push_layer` maps every composite mode that SVG blend modes can't express
  to `mix-blend-mode: normal`.
- **Example:** Noto Color Emoji's 🖥 (`NotoColorEmoji-Regular-COLR.subset.ttf`) draws a 57% black
  fill meant to be composited *into* the stand/keyboard shapes, as a shadow. Painted as `normal`, it
  covers the whole clip-box region: a translucent grey box. `main` (ttf-parser) filled the last
  outline drawn instead, so the shadow was missing.
- **Why it isn't a one-line fix:** read-fonts reports a composite as

  ```text
  push_layer(SrcOver)              ← wrapper
    …backdrop paints…
    push_layer(mode)               ← the real mode only arrives here
      …source paints…
    pop_layer_with_mode(mode)
  pop_layer_with_mode(SrcOver)
  ```

  `GlyphPainter` writes SVG as calls arrive, so the backdrop is already drawn by the time `SrcIn`
  shows up. krilla records an instruction tree first, recognises composites in `pop_layer` (a
  `SrcOver` layer whose last child is a layer), then interprets the tree.
- **krilla's handling** (`interpret_composite`, `crates/krilla/src/text/glyph/colr.rs`):

  | Mode | Output |
  |---|---|
  | `Clear` | nothing |
  | `Src` / `Dest` | only the source / only the backdrop |
  | `SrcOver` / `DestOver` | both, in the corresponding order |
  | `SrcIn` | source through an alpha mask built from the backdrop |
  | `DestIn` | backdrop through an alpha mask built from the source |
  | blend modes | backdrop, then source in a blend-mode group |
  | `SrcOut`, `DestOut`, `SrcAtop`, `DestAtop`, `Xor`, `Plus` | backdrop, then source (plain over) |

**Recommended fix (also fixes 2.2): port krilla's `ColrBuilder`.** Record the glyph into a tree,
then write SVG:

```rust
/// A recorded COLR paint, in the root coordinate space (font units, y-up).
enum Node {
    /// A fill: every path but the last is a clip, the last is filled.
    Filled(Paint, Vec<ClipPath>),
    /// A layer with a blend mode (or plain `SrcOver`).
    Layer(CompositeMode, Vec<Node>),
    /// A composite of two layers, recognised in `pop_layer` like in krilla.
    Composite { source: Vec<Node>, mode: CompositeMode, backdrop: Vec<Node> },
}

struct ClipPath {
    /// SVG path data, already transformed into root space.
    d: String,
    bounds: BoundingBox<f32>,
}

/// An owned brush. Gradients keep the transform active when they were painted.
enum Paint {
    Solid(Color),
    Linear { p0: Point<f32>, p1: Point<f32>, stops: Vec<(f32, Color)>, extend: Extend, transform: Matrix<f32> },
    Radial { /* … */ },
}
```

- **Builder** (a `PaintSink`, like krilla's `ColrBuilder`):
  - `push_clip_glyph`/`push_clip_box` draw through `TransformSink` (with an `SvgSink` +
    `ControlBoundsSink` tee) using the current transform. Paths are stored in root space, so
    `outline_transform` and the tiny-skia inverse in `paint_transform` go away.
  - `fill` pushes `Node::Filled(paint, active clips)` and updates boundedness.
  - `pop_layer_with_mode` applies the boundedness rules (2.2) and composite detection.
  - `finish` returns `bounded.then_some((nodes, bounds))`; `None` means the glyph falls back.
- **Writer** (mirrors krilla's `interpret` / `interpret_composite`):
  - `Filled`: a `<clipPath>` + `<g clip-path>` per clip but the last, then a `<path>` with the fill.
    An unclipped fill inside a valid glyph fills the rectangle `bounds`.
  - `Layer`: `<g style="mix-blend-mode: …; isolation: isolate">`.
  - `Composite` with `SrcIn`/`DestIn`: a
    `<mask mask-type="alpha" maskUnits="userSpaceOnUse" x=… y=… width=… height=…>` holding the mask
    nodes, and `<g mask="url(#mN)">` around the visible ones. Use the glyph `bounds` as the mask
    region; the default `objectBoundingBox` margin of 10% can clip.
- **Also:** run radial gradients through `cut_at_zero_radius` (2.3) when recording; memoize
  `colr_glyph(font, id) -> Option<Arc<(Vec<Node>, BoundingBox<f32>)>>`, used by both
  `should_outline` and `draw_colr_glyph`.
- **Caveats:** `mask-type="alpha"` support in resvg and browsers isn't checked yet. Other COLR tests
  may change slightly (anti-aliasing). The two failing tests should then match the PDF output.

### 2.2 Unclipped COLR fills are dropped (`main` also wrong) — partly fixed by the 2.1 port, uncommitted

- **Problem:** a `PaintSolid` or gradient not under a `PaintGlyph`, with no enclosing `ClipBox`, is
  *unbounded*. `GlyphPainter::fill` intersects the active clips; with none it paints nothing.
  Typical trigger: a `PaintColrLayers` whose first layer is a bare background `PaintSolid`, in a
  glyph without a `ClipBox`. `main` drew the *last outline drawn* instead.
- **resvg** drops the fill with a warning. **krilla** treats the glyph as invalid and falls back to
  SVG, bitmap, then the plain outline.
- **krilla's boundedness rules:** a fill is bounded if any clip is active (tracked per layer). When a
  layer is popped: `Clear` → bounded; `Src`/`SrcOut` → the layer's value; `Dest`/`DestOut` → the
  parent's; `SrcIn`/`DestIn` → layer OR parent; anything else → layer AND parent. Errors (a clip
  glyph without an outline, an empty clip path, an unresolvable palette index) also invalidate the
  glyph. Unclipped fills inside a valid glyph fill the union of all clips.
- **Status:** with the minimal 2.1 port the glyph is invalid like in krilla, but `draw_glyph` has
  no fallback, so it draws tofu instead of the outline (2.11).
- **Fix:** the 2.1 port plus a fallback. A stopgap (unclipped fills cover the `head` bounding box) would make PNG/SVG
  disagree with PDF.
- **Test font:** `~/.cache/typst-lm/colrfix/TypstColrUnclipped.ttf` (sha256 `8386f5e6…8b9a`), built
  by `~/.cache/typst-lm/colrfix/gen` (write-fonts; `colrgen <out.ttf>`). Glyph `A` is an unclipped
  blue `PaintSolid` plus a red square via `PaintGlyph`, no `ClipList`; its plain outline is a
  rectangle. Expected after the fix: the plain outline, as in the PDF. To add a suite test, put the
  font in `typst-dev-assets` and add:
  ```typ
  --- text-colr-unclipped-fill paged ---
  #set text(font: "Typst COLR Unclipped", size: 40pt)
  A
  ```
  The pinned krilla no longer crashes on this font. The generator can be extended with a
  `PaintComposite(SrcIn)` glyph for 2.1.

### 2.3 Radial gradients with a negative radius (regression)

- **Problem:** read-fonts normalizes the stops to 0…1 by moving both circles onto the first and last
  stop (`model/glyph/color/instance.rs`), which can make `r0` (or `r1`) negative. It doesn't cut the
  colour line. `paint_radial_gradient` writes `r0` into `fr`; SVG renderers clamp it to 0 without
  moving the stops, so the colours shift. The TODO above `paint_radial_gradient` describes this.
- **Example:** concentric circles, radii 0 and 256, stops A at −1, B at 0, C at 1. Normalized:
  `r0 = −256`, `r1 = 256`, stops at 0 / 0.5 / 1. Correct: B at the centre out to C. Clamped SVG: A
  at the centre (never visible in the font), B at radius 128. `main` wrote the raw radii and stops,
  which happened to render correctly.
- **Upstream:** unchanged on read-fonts `main`; resvg and krilla also pass `r0` straight through (PDF
  requires radii ≥ 0, so krilla's output is likely wrong too).
- **Fix:** cut at the zero crossing `t* = r0 / (r0 − r1)`:

```rust
/// Cuts a radial gradient where its radius would become negative.
/// Returns `None` if nothing is visible.
fn cut_at_zero_radius(
    c0: Point<f32>, r0: f32, c1: Point<f32>, r1: f32,
    stops: &[(f32, Color)],
) -> Option<(Point<f32>, f32, Point<f32>, f32, Vec<(f32, Color)>)> {
    if r0 >= 0.0 && r1 >= 0.0 {
        return Some((c0, r0, c1, r1, stops.to_vec()));
    }
    if r0 < 0.0 && r1 < 0.0 {
        return None;
    }
    let t = r0 / (r0 - r1);
    let at = c0 + (c1 - c0) * t;
    let color = color_at(stops, t);
    if r0 < 0.0 {
        // Keep t..=1, mapped onto 0..=1.
        let mut out = vec![(0.0, color)];
        out.extend(stops.iter().filter(|s| s.0 > t).map(|&(o, c)| ((o - t) / (1.0 - t), c)));
        Some((at, 0.0, c1, r1, out))
    } else {
        // Keep 0..=t, mapped onto 0..=1.
        let mut out: Vec<_> = stops.iter().filter(|s| s.0 < t).map(|&(o, c)| (o / t, c)).collect();
        out.push((1.0, color));
        Some((c0, r0, at, 0.0, out))
    }
}
```

  `color_at` interpolates (premultiplied) between the stops either side of `t`. For
  `Repeat`/`Reflect`, cutting changes the period: shift both circles by `n` whole periods instead
  (`n = ceil(−r0 / (r1 − r0))`, even for `Reflect`) and leave the stops alone.
- **No suite font hits this.** A test font needs a `PaintRadialGradient` with stops at −1/0/1.

### 2.4 Pad gradients with all stops at one offset (read-fonts bug; regression)

- **Problem:** COLR says that if all stops share one offset and the extend mode is `pad`, the first
  stop's colour is used below that offset and the last stop's at and above it. read-fonts appends a
  copy of the last stop to normalize, but reads the end offset from before the append, so both end
  points move to the same place: a linear gradient with `p0 == p1`, or two equal circles. Only when
  the shared offset isn't 0.
- **Effect on typst:** `GlyphPainter` takes read-fonts' normalized brushes, so it writes a gradient
  with no extent. `main` (ttf-parser) wrote the raw stops.
- **Upstream:** fixed in open PR googlefonts/fontations#2481 (not merged as of 2026-12-06). Nothing
  to do in typst beyond bumping read-fonts once it lands.

### 2.5 Bitmap glyph placement (`draw_raster_glyph`; pre-existing)

- **x bearing sign:** typst uses `Point::new(-x_offset, …)`; resvg and krilla apply
  `+inner_x_bearing` (CBDT `bearingX` / sbix `originOffsetX`). Almost certainly a typst bug. No
  available font shows it (Apple Color Emoji and the Noto CBDT subset have inner `x = 0`), so the
  fix changes no test output.
- **Outer bearings** (`x_bearing()`/`y_bearing()`, for sbix glyphs with outlines) are ignored; resvg
  and krilla apply them:
  ```rust
  let left = Abs::pt(f64::from(raster.x_bearing())) + scale_x * f64::from(raster.inner_x_bearing());
  let bottom = Abs::pt(f64::from(raster.y_bearing())) + scale_y * bottom_px;
  ```
- **Scale:** typst uses `ppem()` (the larger of x/y) for both axes; krilla uses `ppem_x` and
  `ppem_y`. Only differs for non-square strikes.
- **Apple Color Emoji 1/8 em shift: keep it.** All its sbix bearings are `(0, 0)`, so the shift is a
  convention, not font data; resvg and krilla use the same `upem / 8`. Detection: typst compares the
  family name, krilla checks PostScript name `AppleColorEmoji` plus sbix, resvg the PostScript name.
  The PostScript-name check is more robust. Suggested comment: "Apple Color Emoji places its bitmaps
  on the baseline without any offset. Like krilla (and vello), shift them down by 1/8 em to match
  how they're positioned on macOS."

### 2.6 Grapheme cluster split across fonts (pre-existing)

- **Symptom:** with `font: ("Libertinus Serif", "Apple Color Emoji")`, `🙂‍↔️` and `🙂‍↕️` lose the
  🙂: Libertinus supplies the arrow and the re-shaped `🙂 + ZWJ` part comes out empty. With Apple
  Color Emoji alone they render as one glyph.
- **Pre-existing:** a rustybuzz/ttf-parser build of the branch (`issues/typst-base`) behaves
  identically, with both the old and the new Apple Color Emoji.
- **Same cause in open issues:** #6707 (reproduced: with DejaVu Sans first, the Coptic letters under
  combining accents vanish), #6156 and #8489 (not reproduced; fonts not available). Related but
  separate: #8388 (emoji variation selectors ignored in font selection).
- **Fix direction:** when a grapheme cluster is only partly covered by a font, re-shape the whole
  cluster with the next font instead of keeping the covered glyphs.

### 2.7 Glyph-kind priority and COLR failure fallback (pre-existing)

- **Priority:** typst tries bitmap → COLR → SVG → outline; resvg and krilla try COLR → SVG → bitmap
  → outline. Only matters for fonts with several kinds, but then PDF and PNG/SVG disagree.
- **Failure fallback:** not fixed. The `else if` chain only checks that COLR data *exists*, so an
  invalid COLR glyph draws tofu instead of falling back to the SVG glyph or the outline (2.11.1).

### 2.8 SVG-table glyphs (`draw_svg_glyph`; pre-existing)

Compared with krilla-svg's `render_svg_glyph`:
- **Viewport:** typst uses usvg's default size (100×100 without width/height); krilla uses the em
  square and scales the viewBox to it, as the OpenType spec requires. **#6289**, reproduced: EmojiOne
  draws as specks in PNG and correctly in PDF, on both the branch and the dependency bump.
- **`currentColor`:** krilla passes the text colour via a style sheet; typst leaves it black.
  **#4973.**
- **Documents with several glyphs:** typst draws the whole document; resvg and krilla select the
  `glyph{id}` node (krilla falls back to the whole document, e.g. for Twitter Color Emoji).

### 2.9 GSUB feature checks ignore script/language and FeatureVariations (pre-existing)

- **Where:** `determine_shift` (`crates/typst-layout/src/inline/shaping.rs`, typographic
  sub/superscripts) takes the **first** `FeatureRecord` with the tag, reads its default `Feature`
  table and checks the lookup coverages. `has_dtls_feat` (`crates/typst-layout/src/math/text.rs`)
  only checks that a `dtls` record exists.
- **What harfrust shapes with:** the instance's feature variations (`ot/map.rs` `add_lookups`), the
  FeatureVariations 1.1 lookup variations, and only features registered under the run's
  script/language.
- **Consequences:** `determine_shift` can check the wrong lookups (a font with several `sups` records
  for different scripts, or a variable instance whose table is substituted). **#8964** is the
  script/language case: a font with `sups` only under `latn`, and `#super[2]` guessed as another
  script, so typst skips the synthetic superscript but harfrust doesn't apply `sups`. The
  FeatureVariations part and `dtls` have no issue (and #7243 "overzealous dotless i" is unrelated).
- **Fix:** find the feature index through the run's script/language `LangSys` (`math` for `dtls`,
  falling back to `DFLT`); if `instance.feature_variations()` selects a record, take the substituted
  table (`feature_variation_records()[i].feature_table_substitution()` → `substitutions()` by
  `feature_index()` → `alternate_feature()`), else `feature_records()[index].feature()`. For `dtls`,
  check that the resolved feature has lookups. A shared memoized helper could serve both call sites.
  read-fonts `main` has no such helper.

### 2.10 SVG-table glyphs are measured with their fallback outline (pre-existing; fix planned)

- **Problem:** `"bounds"` text edges and `TextItem::bbox` use read-fonts' `extents_exact`, which
  measures the `glyf`/`CFF` fallback outline, not the SVG artwork that is drawn. Example: Twitter
  Color Emoji 😇 at 20pt with `"bounds"` edges sticks out about 2pt below the box (outline bottom 197
  units below the baseline, artwork 403; 2048 upem). An SVG font with no outlines would measure as
  empty. Same before and after the migration.
- **Everyone does this:** read-fonts, harfrust, HarfBuzz, skrifa and ttf-parser ignore the `SVG `
  table for extents. Only FreeType with application-installed OT-SVG hooks, and Firefox, measure the
  artwork. The only upstream mention is a comment on typst #8074 ("SVG glyphs look like a
  nightmare"); #8074 itself (bitmap fonts) is fixed by the branch.
- **Why read-fonts has the other kinds but not SVG:** `GlyphMetrics::extents_exact` tries the
  sources of a `GlyphSourceOrder` (default: `sbix`, `CBDT`, `COLR`, `VARC`, then outlines) until
  one answers. `COLR` is measured by a paint sink like HarfBuzz's `hb-paint-extents`
  (`model/glyph/color/bounds.rs`), bitmaps by their strike metrics. There is no `GlyphSource::Svg`:
  measuring SVG needs an SVG engine, which read-fonts won't depend on. fontations #2177 (glyph
  extents) lists `sbix`, `CBDT`, `COLR`, `VARC` as follow-ups and doesn't mention `SVG `.
- **Decision (2026-12-07):** revisited (was "won't fix" on 2026-12-06); worth fixing in typst.

**Fix plan (in typst):**
- **What to measure:** what the PNG/SVG exporters draw. `draw_svg_glyph` already parses the
  document with usvg and takes `tree.root().bounding_box()` as the image rectangle, in font units
  with y pointing down. So the extents of an SVG glyph are that rectangle, flipped:
  `x_bearing = left`, `y_bearing = -top`, `width`, `height`. The simplest source is the memoized
  `glyph_frame` itself: for an SVG glyph its `GlyphFrameItem::Image(pos, _, size)` is exactly that
  rectangle, so measuring reuses the parse that drawing needs anyway.
- **Where:** one helper, e.g. `FontInstance::extents(gid) -> Option<GlyphExtents<F48Dot16>>`,
  memoized per glyph: if typst would draw the glyph from `SVG ` (has SVG data, no PNG bitmap, no
  COLR, i.e. the `draw_glyph` priority), return the artwork rectangle; else `extents_exact`.
  Call sites to switch over:
  - `FontInstance::edges` (`text/font/mod.rs`): `"bounds"` top/bottom edges, at layout time
    (shaping/inline layout). Only reached when an edge is `"bounds"`.
  - `TextItem::bbox` (`text/item.rs`): used by the PDF tagging bbox (`typst-pdf/src/tags`).
  - math: `typst-layout/src/math/fragment/glyph.rs` (two `extents_exact` calls), for glyph
    stretching and attachments. Rarely SVG, but should agree.
- **Must stay consistent with drawing (2.8):** today typst draws the *whole* document, so measure
  the whole document. Once 2.8 is fixed (render only `glyph{id}`, em-square viewport, `viewBox`
  scale), measure the same element under the same transform. krilla (PDF) already renders only
  the `glyph{id}` element in the em square, so for multi-glyph documents PDF and PNG/SVG
  disagree in both drawing and measuring until 2.8 is fixed. Twitter Color Emoji (one glyph per
  document, ID on the root) is unaffected by this.
- **Fill vs. stroke bounds:** `bounding_box()` is the fill box; strokes and filters reaching past
  it are cut off by the `viewBox` typst writes. `layer_bounding_box()` (or
  `stroke_bounding_box()`) would both draw and measure the full artwork. Check which one usvg 0.47
  offers on `Group`, and whether Twitter emoji has strokes.
- **Cost:** one usvg parse per distinct SVG glyph, shared with drawing via comemo. `edges` and
  `bbox` call it per glyph occurrence, so the helper must be memoized (or go through
  `glyph_frame`, which is).
- **Test:** `TwitterColorEmoji.ttf` is in typst-dev-assets:
  ```typ
  --- text-edge-bounds-svg-glyph paged ---
  #set text(font: "Twitter Color Emoji", top-edge: "bounds", bottom-edge: "bounds")
  #box(stroke: 1pt, "😇")
  ```
  Expected: the box hugs the artwork (today it is ~0.1em too short at the bottom).
- **Upstream alternative:** an extents override hook in read-fonts (dfrg mentions an "extents
  override callback" for scaled metrics in #2177), so callers with an SVG engine can supply
  `SVG ` extents and keep the `GlyphSourceOrder` logic; see section 6.

### 2.11 Known issues of the minimal krilla port (uncommitted)

Checked 2026-12-07 with the review font (`bash ~/.cache/typst-lm/colrport/render.sh <prefix>`, glyphs
A–O, see `~/.cache/typst-lm/krillamin/review*.png`) and by reading the code. "krilla too" means PDF
has the same problem.

1. **No fallback for invalid COLR glyphs (visible).** `draw_glyph` still picks COLR whenever the
   glyph has COLR data and `should_outline` is false for such glyphs, so `finish() == None` draws
   tofu. krilla falls back to SVG, bitmap, then the outline. Review font: A (unclipped fill), B
   (empty-outline layer), C (`SrcAtop`), D (`DestAtop`) are tofu in PNG/SVG and triangles in PDF.
   This makes 2.2 draw tofu instead of the outline. Fix: try the next representation when
   `draw_colr_glyph` returns `None`, and let `should_outline` outline glyphs whose COLR data is
   invalid (if the outline isn't empty, else keep tofu).
2. **Empty clip outline invalidates the glyph** (krilla too). `push_clip` sets `error` when the
   path has no bounds, so a `PaintGlyph` of an empty glyph (e.g. a space-like layer, or an empty
   component in a COLRv0 layer list) rejects the whole glyph, and with (1) draws tofu. HEAD's
   streaming painter drew the rest of the glyph. Fix: an empty, successfully drawn outline is an
   empty clip (clips away its contents); only lookup/draw failures are errors. No suite test; a
   small COLRv0 glyph with an empty layer would cover it.
3. **Unbalanced transform pops are ignored** (krilla errors on underflow). `pop_transform` silently
   does nothing on an empty stack, the stack starts with an identity entry so one extra pop goes
   unnoticed, and `finish` doesn't check that the transform, clip and layer stacks are balanced
   (with an unclosed layer, `finish` returns that layer's instructions). read-fonts always
   balances its calls, so this only matters as a robustness check. Fix: error on underflow, start
   with an empty stack, and require all stacks to be back at their base in `finish`.
4. **Clips applied per fill** (krilla too; visible at edges). Each fill gets its own copy of all
   active clips, so two fills sharing a clip anti-alias the shared edge twice: the lower layer
   leaks through. Review font E: purple fringe (e.g. `#9F63C3`) around the blue diamond that fully
   covers a red one. Fix: apply a clip once around everything painted inside it.
5. **`SrcOut`, `DestOut`, `SrcAtop`, `DestAtop`, `Xor`, `Plus` painted source-over** (krilla too).
   `Out` modes also paint the cut-out side (G, H: bar drawn over the square instead of cut out; I:
   plain square instead of nothing). `Atop` modes paint beyond the covered operand. Fix: inverted
   luminance masks for `Out`, masks for `Atop` (both done in the full port).
6. **`Atop` boundedness requires both operands** (krilla too). `SrcAtop` only needs the backdrop
   bounded, `DestAtop` the source; krilla's `_ => bounded && parent` rejects valid glyphs (C, D).
7. **Covering rectangles are exactly the glyph bounds.** Unclipped fills inside a valid glyph and
   the mask region use the bounds rectangle, whose own edges are anti-aliased into the result.
   `SrcIn` of a square into an unclipped backdrop loses ~5% edge coverage in the full-port
   measurements. Fix: extend the rectangles past the bounds.
8. **No size limits** (krilla too). Every fill copies the path data of all active clips, so memory
   and the written SVG grow with fills × clip path size (a 1000-fill layer list under a large clip
   outline recorded ~20 MB in the full port's test). Only read-fonts' paint graph limits apply.
   (The nested-`Atop` SVG blowup of the full port doesn't apply, since `Atop` is source-over.)
9. **Unknown palette index uses the foreground colour** (krilla: glyph invalid). Kept from HEAD;
   the context colour is always black (2.8-like issue for COLR), and always palette 0.
10. **Sweep gradients not drawn**, but still count as bounded fills (HEAD and resvg too; krilla
    draws them). Radial gradients with a negative radius as in 2.3.
11. **No caching of the recording.** `glyph_frame` is memoized, but `should_outline` can't tell an
    invalid COLR glyph apart without recording it again (relevant once (1) is fixed).
12. **No in-repo regression tests** for any of the above; the review font only lives in
    `~/.cache/typst-lm/colrfix`.

## 3. Dependency bump: which open issues it fixes

Tested by building typst with every dependency at its latest `main` (all checked out 2026-12-06):

| Dependency | Branch | Tested |
|---|---|---|
| resvg/usvg | 0.47 | `main` `bb15b79` (0.50.0, unreleased) |
| krilla, krilla-svg | rev `09cd8eb` | `main` `b34af92`, dependencies bumped by hand |
| hayro (+ hayro-svg, hayro-syntax, hayro-write) | rev `a728f7c` | `main` `2caf278` (0.9.0 + unreleased), skrifa → 0.50 |
| subsetter | 0.2.6 | `main` `8221117`, skrifa → 0.50, write-fonts → 0.56 |
| fontdb | 0.23 | 0.24 |
| harfrust | 0.16.2 | `main` `ea89de1` |
| read-fonts / skrifa | 0.47 / 0.50 | fontations `main` `6c391a04` |

Workspace: `~/.cache/typst-lm/depbump/` (`typst/` = the branch with bumped deps, `typst-base/` = the
same commit unchanged, both built as release CLIs; patches in `patches/`; reproductions in
`repro/t/`, outputs in `repro/out-{base,bump}/`).

**Dependency graph:** ttf-parser and rustybuzz are gone, and one copy each of read-fonts, skrifa,
font-types, harfrust and fontdb is compiled. (glifo, an optional vello_cpu dependency, keeps a
skrifa 0.49 entry in `Cargo.lock` but isn't built.) Remaining minor duplicates: krilla's
imagesize 0.14 vs usvg's 0.15, and roxmltree 0.20 via fontdb's fontconfig parser.

**Changes the bump needs** (all in the patches):
- **krilla:**
  - Port `simple-text` shaping to harfrust 0.16: store an owned `harfrust::Font` and shape with
    `ShaperFont::new(..)` + `harfrust::shape`. typst disables `simple-text`, but krilla-svg turns it
    on through default features, so it is compiled.
  - skrifa 0.50: SVG-table `glyph_data` now returns an `Option`.
  - Keep pdf-writer on the git rev and `[patch]` hayro's crates.io pdf-writer 0.15 to it; krilla
    needs API that isn't released yet.
- **krilla-svg:**
  - usvg's bounding boxes now return `Option`.
  - New `BlendMode::PlusLighter`: PDF has no equivalent; mapped to `Normal` in the test.
  - **Pass `fr: rg.fr()` for radial gradients:** it is hardcoded to `0.0`, so PDF export ignores
    focal radii (needed for #7760).
- **subsetter:** only the version bumps; its tests pass as before.
- **typst:**
  - `tree.root().bounding_box()` returns `Option` (`color.rs`).
  - Enable usvg's `svgz` feature (it is now optional) and handle `usvg::Error::SvgzFeatureNotEnabled`.
  - hayro 0.9: `render_annotations` → `render_content: RenderContent::PAGE`; sizes move to
    `PixmapSettings`; read the pixmap with `data_as_u8_slice()`; set `hinting: false` to keep the
    current output (hayro now hints text by default).
  - `[patch]` the fontations git source too: harfrust `main` depends on fontations `main` by git.

**Test suite with the bump:** 3865 passed, 36 failed. Apart from the two 2.1 failures:
- **24 tests:** PDF bytes only (one, `counter-page-bundle`, is a bundle test). The 6 rasterized
  (`counter-page`, `text-font-variable-wght`, `issue-8726-text-colr-clip-box`,
  `shaping-font-fallback`, `form-textbox-auto-default-font`, `math-font-fallback-class`) render
  pixel-identically; the embedded font streams differ slightly (new subsetter/skrifa/write-fonts).
- **`image-pdf-base14-fonts`, `image-pdf-multiple-pages`, `image-pdf-complex`:** hayro's rasterizer
  and SVG converter; anti-aliasing only.
- **`image-svg-variable-font`:** usvg's text now uses harfrust/skrifa; anti-aliasing only.
- **6 text tests:** sub-pixel PNG differences (under 3 pixel-equivalents each).
- No regressions found.

**Open issues the bump fixes** (each issue's own example, run on both builds; PNG and PDF compared):

| Issue | Fixed by | PNG | PDF | Notes |
|---|---|---|---|---|
| #8854 text in nested SVG groups offset | usvg | ✅ | ✅ | |
| #7794 path arcs wrong under a no-op filter | usvg | ✅ | ✅ | |
| #6595 CSS class `fill` not applied | usvg | ✅ | ✅ | |
| #7760 radial gradient focal radius wrong after re-embedding | usvg + krilla-svg | ✅ | ✅ with krilla-svg fix | PDF needs `fr` passed through (see above) |
| #6244 slow blur filters | resvg filters (filtra) | 85 → 59 ms | **529 → 80 ms** | the issue's own SVG; output unchanged |
| #9075 SVG export merges tiling patterns of a PDF image | hayro-svg | — | — | SVG export: red+red → red+blue |
| Gradients in PDF images shifted by 0.5pt in SVG export | hayro-svg `ad138a5` | — | — | no issue; also affects the test report's PDF view |

**Not fixed by the bump** (identical output on both builds):
- **SVG images:**
  - #3654 (`oklab()`), #6018 (`vector-effect`), #6180 (`rx` in CSS);
  - #9058 (`<symbol>` circles filled black; wrong in PNG too);
  - #6035 (text missing in PDF);
  - #6823 (generic `sans-serif` rendered serif);
  - #7432 (PDF/UA error with a variation selector in SVG text);
  - #7726 (empty `href` error; typst's own loader);
  - #7262 (annotations of PDF images; typst renders page content only, by design).
- **Font/shaping** (harfrust and fontations `main` change none of these):
  - #6707, #6156, #6274, #9090, #7955, #5683, #7396, #9104, #4624, #5990, #8667;
  - #8966 (krilla panics on a word over 64 KiB of multi-byte text; still on krilla `main`, and no
    krilla issue).
- **Already fine on the branch** (couldn't reproduce):
  - #5174 (nested SVGs in PDF): PNG and PDF agree with the source.
  - #7330 (zero-length round-cap paths): krilla writes `m … l` with round caps, which poppler
    draws as dots; any remaining report is viewer-specific.
  - #6783 (nondeterministic SVG text): 8 compiles give identical PDFs on both builds.

## 4. Comparison with resvg and krilla

Compared against resvg `main` (`bb15b79`: `crates/usvg/src/text/{colr,cache,flatten,layout}.rs`)
and krilla `main` (`b34af92`: `crates/krilla/src/text/glyph/*`, `crates/krilla-svg/src/lib.rs`).

**COLR painter (`GlyphPainter`, before the 2.1 port): matched usvg `main`.** Both are on the read-fonts `PaintSink`, with
the same structure. Differences: typst skips updating `outline_transform` on an outline failure
(harmless); typst computes clip bounds in root space from transformed control points (equal or
tighter than usvg's mapped local box); path syntax `M1,2` vs `M 1 2`; usvg warns on unclipped fills.

| Area | typst (PNG/SVG) | resvg `main` | krilla `main` (PDF) |
|---|---|---|---|
| Glyph-kind priority | bitmap > COLR > SVG > outline | COLR > SVG > bitmap > outline | COLR > SVG > bitmap > outline |
| COLR paint failure | tofu (2.11) | — | falls back to SVG, bitmap, outline |
| Composite modes | krilla's (2.1 port) | blend modes only; others → `normal` | `SrcIn`/`DestIn` via alpha masks; `Src`/`Dest`/`DestOver`/`Clear`; `Out`/`Atop`/`Xor`/`Plus` → source-over |
| Clips | applied per fill, like krilla | — | applied per fill (shared edges anti-aliased repeatedly) |
| Empty clip outline | glyph invalid → tofu | — | glyph invalid → fallback |
| Unbalanced transform pop | ignored | — | glyph invalid |
| Size limits | read-fonts' 16,384 nodes | read-fonts' | read-fonts' |
| Unclipped fill | glyph invalid → tofu | dropped (warning) | glyph invalid → fallback |
| Sweep gradients | not drawn | not drawn | supported |
| Radial gradient with negative `r0` | written as is | written as is | written as is |
| Palette | always palette 0 | always palette 0 | selectable |
| Bitmap inner x bearing | `-x` | `+x` | `+x` |
| Bitmap outer bearings | ignored | applied | applied |
| Bitmap scale | `ppem()` for both axes | `ppem_x` | `ppem_x` / `ppem_y` |
| Apple Color Emoji detection | family name | PostScript name | PostScript name + sbix |
| Apple Color Emoji shift | 1/8 em down | 1/8 em down | 1/8 em down |
| SVG glyph, multi-glyph document | whole document | `glyph{id}` node | `glyph{id}` node, else whole document |
| SVG glyph viewport | usvg default (100×100) | — | em square |
| SVG glyph `currentColor` | black | — | text colour |

**Other upstream `main` changes relevant to typst:**
- **read-fonts:** variable COLR `ClipBox` deltas are computed in f64 and rounded outward
  (`23b374d5`); only variable colour fonts are affected.
- **harfrust:** HarfBuzz-parity shaping fixes (USE, Indic, Arabic fallback, automatic fractions,
  ranged-feature precedence, legacy `kern` selection, AAT). No public API changes; no suite or
  reproduction output changed with them.
- **hayro:** gradient offset fix (`ad138a5`), text hinting on by default, `render_content` flags.

**`PaintSink::paint_cached` (not worth it):** returning `PaintCached::Ok` for nested
`PaintColrGlyph` would let the SVG painter emit each nested glyph once and `<use>` it. But
coordinates are baked into paths, fills depend on the active clips, and each COLR glyph is its own
SVG document, so reuse only helps within one glyph. With the 2.1 port, nested glyphs could be
recorded once in the tree instead.

## 5. Other implementations to use as references

Every project below gets the paint traversal from a shared layer (read-fonts/skrifa or
`hb-paint`) and then reimplements everything after it: picking the representation, validity,
composite semantics, bitmap placement, SVG-glyph rules. When fixing something here, check how
these handle it; they often already have the fix (or the bug report).

| Project | Where | COLR | Bitmaps | SVG glyphs | Notes |
|---|---|---|---|---|---|
| krilla (PDF) | `crates/krilla/src/text/glyph/{colr,bitmap,svg}.rs` | recorded tree; `SrcIn`/`DestIn` masks | outer + inner bearings, per-axis scale | `glyph{id}`, em-square viewport, `viewBox` scale | what typst's PDF uses; #433 sbix, #436 palette, #437 boundedness, #474 SVG glyphs |
| usvg/resvg | `usvg/src/text/` (`colr.rs`, `flatten.rs`) | streaming; Porter-Duff → `normal`; unclipped fills dropped | PNG only (#1115 adds mask/BGRA) | `glyph{id}` | typst's `<text>` in SVG images |
| vello (glifo) | `glifo/src/{colr,glyph}.rs` | native compositing, sweep gradients; paint errors ignored | strike by draw size; Apple shift | none | #1982 negative radius (= 2.3); #982 Apple detection; #1306/#1307/#1685 bitmap position |
| swash | `src/scale/color.rs`, `src/scale/bitmap/` | own COLR rasterizer | own CBDT/sbix decoding | none | recent bitmap fixes (#153–#159; #147 sbix `flip`); code not read yet |
| HarfBuzz (C++) | `src/hb-paint*`, `hb-vector*`, `hb-raster*`, `hb-cairo*` | three backends: cairo, raster, vector (SVG + PDF) | yes | hb-vector embeds images (not checked for `SVG ` glyphs) | **closest to the full port**: #6863 writes Porter-Duff modes in SVG and PDF by keeping, dropping, reordering or masking the two groups, sizes masks to what they mask, clips everything out for an empty clip, draws sweep gradients as wedges; #6862/#6864/#6865 are the per-backend siblings. `hb-paint-extents` is what read-fonts' COLR bounds follow. |

- harfrust only ports HarfBuzz's *shaping*; it has no paint, COLR, SVG or bitmap code. parley is
  layout only and draws through glifo.
- **Bitmap sign check:** fontations #2174 (LaurenzV, merged 2026-09-30) fixed sbix placement (the
  `yMin` shift only with `glyf` outlines; `hmtx` lsb otherwise ignored) after comparing vello
  with Chrome/CoreText on a grid of metric combinations; read-fonts 0.47 has it
  (`sbix_bearings`). glifo uses `-bearing_x` / `-inner_bearing_x` and reportedly renders that grid
  correctly, so whether glifo's sign is wrong (as `../glyph-scene`'s README assumes) is
  unverified. The test font from #2174 is the right fixture to settle it and to check 2.5.

## 6. Moving glyph resolution into fontations

read-fonts' `model` already has most of the shared layer's foundations, so `../glyph-scene` could
largely become additions there rather than a new crate:

- **Priority is already a concept:** `model::glyph::GlyphSource` (`Sbix`, `Cbdt`, `Ebdt`, `Colr`,
  `Varc`, `Glyf`, `Cff2`, `Cff`, `Type1`) and `GlyphSourceOrder` (packed preference list), used by
  outlines, bitmaps and extents. Missing: an `Svg` source, and one lookup that resolves a glyph
  through the order, e.g. `font.glyph(gid, order) -> Option<Glyph>` with
  `Glyph::{Color, Bitmap, Svg, Outline}`, skipping representations that are missing or invalid.
  That one function ends the priority/fallback disagreements (2.7, 2.11.1).
- **Bitmap placement:** read-fonts already computes outer and inner bearings (with #2174's sbix
  rules). A `BitmapGlyph::transform()` (pixel space → font units) would end the sign and scale
  disagreements (2.5).
- **SVG glyphs:** read-fonts returns the raw document bytes. It could add decompression, the
  `glyph{id}` element ID, and the spec's coordinate rules (em-square viewport, `viewBox` scale,
  y flip) as data, leaving rendering to the caller (2.8).
- **COLR validity:** `color/bounds.rs` already tracks `Unbounded` vs bounded paint (as
  `hb-paint-extents`). Exposing "this glyph paints an unbounded area" gives everyone the same
  validity rule instead of krilla's ad-hoc one (2.2, 2.11.2, 2.11.6).
- **Extents for SVG (2.10):** an override hook in `GlyphMetrics` for sources read-fonts can't
  measure, so callers with an SVG engine plug in `SVG ` extents.
- **Probably not in read-fonts:** the recorded paint tree with composite semantics and the
  SVG/PDF writers. That is renderer territory; it fits a separate crate (in the fontations
  workspace or not), comparable to HarfBuzz's hb-vector living next to hb-paint. read-fonts does
  ship `SvgSink` for outlines, so a recording sink (not a writer) might be acceptable there.
- **Where to propose it:** fontations #2175 "Code duplication in our crates" (dfrg, open) is the
  existing thread for moving duplicated logic into `model`; colour-glyph resolution is not on its
  list yet. Related open issues: #593 (bitmap access interfaces), #333 (bitmap-specific metrics).
  A proposal should come with the evidence above (five implementations, the disagreement table in
  section 4) and the `../glyph-scene` API as a sketch.

### 6.1 API sketch

Three layers. Only the first touches fontations; the second is a new crate; the third is what each
renderer keeps.

**Layer 1: read-fonts `model::glyph` (data and rules, no rendering, no_std-friendly)**

```rust
// New source; GlyphSourceOrder gains it. DEFAULT (for measuring) leaves it out, so nothing
// changes for callers without an SVG engine.
pub enum GlyphSource { Sbix, Cbdt, Ebdt, Colr, Svg, Varc, Glyf, Cff2, Cff, Type1 }

// model::glyph::svg — like ColorGlyphs / BitmapStrikes.
impl Font { pub fn svg_glyphs(&self) -> SvgGlyphs<'_>; }
impl<'a> SvgGlyphs<'a> { pub fn get(&self, glyph: GlyphId) -> Option<SvgGlyph<'a>>; }
impl<'a> SvgGlyph<'a> {
    pub fn glyph_id(&self) -> GlyphId;
    /// The raw document (possibly gzip). Shared by every glyph in `document_range`,
    /// so engines can cache one parse per document.
    pub fn document(&self) -> &'a [u8];
    pub fn is_compressed(&self) -> bool;
    pub fn document_range(&self) -> RangeInclusive<GlyphId>;
    /// "glyph{id}": the element to render (spec rule; the root if it carries the ID).
    pub fn element_id(&self) -> impl Display;
    /// SVG user space (em-square viewport, y down, origin at the glyph origin) to font units
    /// (y up), before the document's own `viewBox`, which only the engine can read.
    pub fn transform(&self) -> Matrix<f32>;
}

/// Implemented by an SVG engine (usvg, a browser, ...), so metrics can measure SVG glyphs.
pub trait SvgGlyphEngine {
    /// The artwork's extents in font units, or `None` if the document can't be rendered.
    /// Engines should honour the spec rules above (element, viewport, viewBox) and cache
    /// per `document_range`.
    fn extents(&self, glyph: &SvgGlyph<'_>) -> Option<GlyphExtents<f32>>;
}

impl<'a> GlyphMetrics<'a> {
    /// Lets `GlyphSource::Svg` in the extents order answer through `engine`.
    pub fn with_svg_engine<'e>(self, engine: &'e dyn SvgGlyphEngine) -> GlyphMetrics<'a, 'e>;
}

impl<'a> BitmapGlyph<'a> {
    /// Pixel space (y down) to font units (y up): outer and inner bearings, per-axis strike
    /// scale, origin corner, and (open question) the Apple Color Emoji shift.
    pub fn transform(&self) -> Matrix<f32>;
}

impl<'a> ColorGlyph<'a> {
    /// Whether the paint graph is valid and every fill is bounded (via color/bounds.rs).
    pub fn is_bounded(&self) -> bool;
}

/// Every representation of a glyph, in `order`, skipping missing data and COLR glyphs that
/// fail `is_bounded`. A renderer draws the first one it can and moves on if drawing fails
/// (e.g. the SVG doesn't parse), so read-fonts needn't know what each renderer supports.
pub enum Glyph<'a> { Bitmap(BitmapGlyph<'a>), Color(ColorGlyph<'a>), Svg(SvgGlyph<'a>), Outline(OutlineGlyph<'a>) }
impl Font { pub fn glyphs(&self, glyph: GlyphId, order: GlyphSourceOrder) -> impl Iterator<Item = Glyph<'_>>; }
```

- Precedent for the hook: `ScaledGlyphMetrics::with_glyph_extents(Option<&dyn Fn(GlyphId) ->
  Option<GlyphExtents>>)` exists (replaces all measuring). The SVG hook is the per-source version,
  so bitmaps/COLR/outlines keep read-fonts' measurement.
- The same `GlyphSourceOrder` drives `glyphs()` and extents, so a renderer that passes one
  order to both measures exactly what it draws.

**Layer 2: a new crate (`../glyph-scene`, renamed; fontations workspace or linebender), depends
on read-fonts only, renderers optional**

- `ColrRecorder: PaintSink` → validated `ColrTree` (`Fill`/`Clip`/`Layer`/`Composite` nodes,
  clips applied once, composites paired, `Atop` boundedness, size budget, negative-radius cut,
  context colour symbolic). Documented compositing semantics per mode, so every renderer draws
  the same thing.
- Optional writers: `svg` (masks for `In`/`Out`/`Atop`, covering rectangles with margins, size
  check; the full port's writer) and `tiny-skia` (reference rasterizer, also usable by
  typst-render). PDF stays in krilla, vello's `DrawSink` in glifo; both read the tree.
- Optional `usvg` feature: `impl SvgGlyphEngine for UsvgEngine` (or this lives in usvg itself,
  which already depends on read-fonts). Measures and renders one element with the layer-1 rules.
- Shared fixtures: write-fonts-built test fonts (the review font's cases), #2174's sbix grid,
  pixel tests through the reference rasterizer.

**Layer 3: what typst would look like**

```rust
// One order for drawing and measuring (typst today: bitmap > COLR > SVG > outline).
const ORDER: GlyphSourceOrder = GlyphSourceOrder::new(&[Sbix, Cbdt, Colr, Svg, Varc, Glyf, Cff2, Cff, Type1]);

/// usvg-backed engine; parses each SVG document once (comemo).
struct TypstSvg<'a>(&'a FontInstance);
impl SvgGlyphEngine for TypstSvg<'_> {
    fn extents(&self, glyph: &SvgGlyph) -> Option<GlyphExtents<f32>> {
        svg_glyph_tree(self.0, glyph.glyph_id())?.extents()   // #[comemo::memoize]
    }
}

impl FontInstance {
    /// Used by `edges`, `TextItem::bbox` and math instead of `extents_exact` (fixes 2.10).
    pub fn extents(&self, gid: GlyphId) -> Option<GlyphExtents<F48Dot16>> {
        self.read().glyph_metrics()
            .with_extents_source_order(ORDER)
            .with_svg_engine(&TypstSvg(self))
            .extents_exact(gid)
    }
}

#[comemo::memoize]
pub fn glyph_frame(font: &FontInstance, gid: GlyphId) -> Option<GlyphFrame> {
    for glyph in font.read().glyphs(gid, ORDER) {
        let item = match glyph {
            Glyph::Bitmap(b) => draw_png(b.pixels(), b.transform()),          // fixes 2.5
            Glyph::Color(c)  => glyph_scene::record(&c, &opts)                // fixes 2.1/2.2/2.11
                                    .and_then(|t| glyph_scene::svg::write(&t, &svg_opts)),
            Glyph::Svg(s)    => draw_svg(svg_glyph_tree(font, s.glyph_id())?), // fixes 2.8
            Glyph::Outline(_) => return None, // `should_outline` = first glyph is an outline
        };
        if let Some(item) = item { return Some(item); }   // else fall back (2.7)
    }
    Some(tofu(font, gid))
}
```

- `should_outline` becomes "the first representation `glyph_frame` would draw is the outline"
  (memoized), replacing the hand-written table checks.
- `color.rs` keeps only frame construction; the builder, bitmap maths and SVG-glyph rules move
  out. krilla does the same with its PDF interpreter, so PDF and PNG/SVG agree by construction.
- Until read-fonts has the hook, 2.10 can be fixed in typst alone (the helper above with a
  manual "is this glyph drawn from SVG?" check), and switched to the hook later.


### 6.2 Progress on fontations branch `shared` (uncommitted, 2026-12-07)

- Done: `GlyphSource::Svg`, `Font::glyphs` / `Glyph`, `SvgGlyphs` + `SvgGlyphEngine`
  (metrics measure SVG glyphs through it), `BitmapGlyph::transform`,
  `ColorGlyph::is_bounded`.
- Done: `ColorGlyph::record(&RecordOptions) -> Result<Recording, Error>`
  (`model/glyph/color/recording.rs`), ported from glyph-scene. Composite
  boundedness now matches HarfBuzz exactly (`SrcAtop`/`DestAtop` need both
  sides); a missing/malformed clip outline is an empty clip (as `BoundsSink`);
  size limit `limits::MAX_COLOR_RECORDING_SIZE` = 16 MB (Noto Color Emoji COLR
  max measured 2.4 MB; two stress glyphs in krilla's `colr_test_glyphs.ttf`
  exceed 64 MB and are rejected in <20 ms).
- Done: `Font::is_apple_color_emoji()` (cached), sbix outer bearings become
  `(0, -upem/8)` for it, so `BitmapGlyph::transform` carries the shift; extents
  unchanged. Recognizes `AppleColorEmoji` **and `.AppleColorEmojiUI`** (face 1
  of the macOS ttc, which krilla's and typst's checks both miss).
- Left: COLR → SVG writer stays in typst (only SVG/PNG export needs it);
  usvg `SvgGlyphEngine`; CHANGELOG; typst adoption (drop typst's own Apple
  shift and family check, use `record`); proposal in fontations#2175 after
  user OK.
- Done (typst, uncommitted, on top of 69b7c6b85): `[patch.crates-io]` read-fonts/font-types
  → `../fontations`; `color.rs` uses `Font::glyphs` (sbix, CBDT, COLR, SVG, falls
  through on failure, outline last), `ColorGlyph::record` + a tree writer,
  `BitmapGlyph::transform` (Apple shift central; typst's family check removed). Added
  `PathElement::apply` in read-fonts. 6 PNG refs + SVG hashes updated: edge AA only
  (peak 7.5%, <0.01% of pixels >1%).
- Next idea: typst-render draws `Recording` with tiny-skia 0.12 directly (has two-point
  radial, sweep, all blend/Porter-Duff modes, masks); writer stays for typst-svg only.

## 7. Status after the switch to `ColorGlyph::record` + tiny-skia PNG (2026-12-07, uncommitted)

typst: `glyph_frame` yields `GlyphFrameItem::Colr(pos, size, Arc<Recording>)`; typst-render draws
it with tiny-skia (`crates/typst-render/src/colr.rs`: pixmap per layer over the glyph's device
area, clips as masks applied once, all 28 composite modes native, sweep gradients); the SVG
writer in `crates/typst-svg/src/colr.rs`, rewritten after HarfBuzz `hb-vector-paint-svg.cc` (2026-12-07). 8 PNG refs
updated: edges sharper (no resample of an intermediate SVG image).
Review font (`~/.cache/typst-lm/recordswitch/review-stack.png`: new PNG / old PNG / PDF).

| Item | Status |
|---|---|
| 2.1 SrcIn/DestIn | fixed (SVG masks; PNG native) |
| 2.2 unclipped fills | fixed: glyph invalid → falls back to outline (A matches PDF) |
| 2.3 negative radius | fixed in recorder (PNG+SVG); PDF (krilla) still wrong |
| 2.4 pad, stops at one offset | fixed on `shared` (read-fonts `instance.rs` + skrifa's copy): end offset taken after the appended stop, as Skia does; linear, radial and sweep; 3 unit tests; 4 `colrv1_json` baselines regenerated (old ones encoded `p0 == p1` / `start == end`, two also had junk lines from an interleaved rebaseline). Coincident-stop sweeps now match HarfBuzz |
| 2.5 bitmap placement | fixed (x sign, outer bearings, per-axis ppem, Apple shift central incl. `.AppleColorEmojiUI`); Apple not visually checked in typst |
| 2.6 cluster split across fonts | open (shaping; #6707) |
| 2.7 priority | fixed: COLR > SVG > sbix > CBDT > outline (`FRAME_SOURCES`), = HarfBuzz `hb_ot_paint_glyph_or_fail`, resvg, krilla. HarfBuzz *extents* use sbix > CBDT > COLR > outline (never SVG), inconsistent with its painting; typst measures the source it draws |
| 2.8 SVG glyphs (viewport, currentColor, multi-glyph docs) | fixed: em-square viewport + viewBox scaling (#6289: EmojiOne matches PDF); text colour as root `color` attribute unless the root sets one (#4973; a font's own `color` wins, per spec); glyph element drawn with `<use>` semantics as the spec requires (other glyphs not drawn, ancestors' transforms not applied). Checked against Firefox 161 with `~/.cache/typst-lm/svgglyph/TypstSvgReview.ttf` (gen/make.py): A–F agree except A, where Firefox leaves `currentColor` black (spec only recommends the text colour). `context-fill` (G) not drawn: deprecated, support "not required or recommended"; Firefox draws it. krilla (PDF) still overrides root `color` and applies ancestor transforms |
| 2.9 GSUB feature checks | open (#8964) |
| 2.10 SVG glyph extents | fixed: `UsvgEngine` implements read-fonts' `SvgGlyphEngine` (usvg `layer_bounding_box` of the selected glyph); `Font::glyph_extents` measures the drawn source; test `text-edge-bounds-svg-glyphs` |
| 2.11.1 no fallback | fixed |
| 2.11.2 empty clip | fixed (empty clip; B now drawn, PDF still falls back) |
| 2.11.3 unbalanced pops | fixed (recorder errors, checks balance) |
| 2.11.4 clips per fill | fixed (once per clip) |
| 2.11.5 Out/Atop/Xor/Plus | fixed in PNG and SVG (SVG writer follows HarfBuzz `hb-vector-paint-svg.cc`: alpha-in-luminance masks, `Atop`/`Xor` as two masked parts with `plus-lighter`); PDF (krilla) still source-over |
| 2.11.6 Atop boundedness | by decision: HarfBuzz rule (both); C, D fall back to outline like PDF |
| 2.11.7 covering rects = bounds | fixed: fills and mask regions cover the bounds outset by their size (PNG and SVG); I's ring gone |
| 2.11.8 size limits | fixed: recording capped at 16 MB; SVG writes each clip outline once (`<use>`), review SVG 23.6 MB → 132 KB; `Atop`/`Xor`/`DestAtop` degrade to `SrcOver`/`DestOver` past `MAX_RENDERED_NODES` = 2^12 (HarfBuzz `affords`); librsvg's own reference limit drops a 55-deep `SrcAtop` chain at 2^14, draws it at 2^13 |
| 2.11.9 palette / foreground | foreground = text colour; unknown index → invalid (fallback). Palette always 0: the spec default and what HarfBuzz (`--font-palette` default 0), krilla and resvg use; choosing another needs a user-facing option (cf. CSS `font-palette`). SVG glyphs: `var(--colorN[, fallback])` now resolved from palette 0, else the fallback (usvg has no `var()`; previously drew black; Firefox draws the fallback) |
| 2.11.10 sweep | fixed: PNG (tiny-skia) and SVG (HarfBuzz wedge port) agree with `hb-raster` on all 72 sweep glyphs of `colr_test_glyphs.ttf` (PNG vs SVG 0.25% px, edges/seams). tiny-skia pads a sweep past its end with the *first* stop at offset 1 (wrong after a hard end stop, and for coincident angles): typst-render spreads padded sweeps over 0–360° instead |
| 2.11.11 caching | fixed (`draw_glyph` memoized, shared by `should_outline`) |
| 2.11.12 regression tests | partly: `text-edge-bounds-svg-glyphs`. COLR/SVG text-colour, composite and sweep tests need fonts not in typst-dev-assets (review fonts in `~/.cache/typst-lm/{colrfix,svgglyph}`) |

PNG COLR rasterization cached (typst-render `colr::rasterize`, memoized on font, glyph, colour, linear transform and subpixel offset snapped to 1/4 px; glyphs over 512×512 px painted directly): 3000 Noto COLR emoji at 4× render 2.46 s → 2.05 s (exact offsets: no hits, no gain); 7 PNG refs changed by edge AA only;
PDF still uses krilla's own COLR code (differs for B, G, H, negative radii);
`[patch.crates-io]` points at `../fontations`.
