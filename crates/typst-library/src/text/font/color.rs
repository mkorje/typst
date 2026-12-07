//! Utilities for color font handling

use std::fmt::Write;
use std::io::Read;
use std::sync::Arc;

use read_fonts::model::glyph::bitmap::{BitmapGlyph, Pixels};
use read_fonts::model::glyph::color::{ColorGlyph, RecordOptions, Recording, Rgba};
use read_fonts::model::glyph::svg::{SvgGlyph, SvgGlyphEngine};
use read_fonts::model::glyph::{Glyph, GlyphSource, GlyphSourceOrder};
use read_fonts::model::metrics::GlyphExtents;
use read_fonts::types::{F48Dot16, GlyphId};

use crate::foundations::Bytes;
use crate::layout::{Abs, Point, Rect, Size};
use crate::text::FontInstance;
use crate::visualize::{
    Color, ExchangeFormat, FixedStroke, Geometry, Image, Paint, RasterImage, Shape,
    SvgImage,
};

/// The representations of a glyph that are drawn into a frame instead of
/// outlined, in the order they are tried. As in krilla (PDF export) and
/// resvg: `COLR`, then `SVG `, then color bitmaps.
const FRAME_SOURCES: GlyphSourceOrder = GlyphSourceOrder::new(&[
    GlyphSource::Colr,
    GlyphSource::Svg,
    GlyphSource::Sbix,
    GlyphSource::Cbdt,
]);

/// Whether this glyph should be rendered via simple outlining instead of via
/// `glyph_frame`.
pub fn should_outline(font: &FontInstance, glyph_id: GlyphId) -> bool {
    !font.read().outline_glyphs().is_empty() && frame_source(font, glyph_id).is_none()
}

/// The representation a glyph is drawn from by [`glyph_frame`], or `None` if
/// it is outlined (or drawn as a tofu).
pub fn frame_source(font: &FontInstance, glyph_id: GlyphId) -> Option<GlyphSource> {
    let instance = font.read();
    let has_frame_sources = !instance.color_glyphs().is_empty()
        || !instance.svg_glyphs().is_empty()
        || !instance
            .bitmap_strikes_with(GlyphSourceOrder::COLOR_BITMAPS)
            .is_empty();
    if !has_frame_sources {
        return None;
    }
    draw_glyph(font, glyph_id, Color::BLACK).map(|(source, _)| source)
}

/// Measures the ink of a glyph in font units, from the representation it is
/// drawn from.
pub fn glyph_extents(
    font: &FontInstance,
    glyph_id: GlyphId,
) -> Option<GlyphExtents<F48Dot16>> {
    let order = match frame_source(font, glyph_id) {
        Some(source) => GlyphSourceOrder::new(&[source]),
        None => GlyphSourceOrder::OUTLINES,
    };
    let engine = UsvgEngine(font);
    font.read()
        .glyph_metrics()
        .with_extents_source_order(order)
        .with_svg_engine(&engine)
        .extents_exact(glyph_id)
}

/// Measures SVG glyphs as [`glyph_frame`] draws them.
struct UsvgEngine<'a>(&'a FontInstance);

impl SvgGlyphEngine for UsvgEngine<'_> {
    fn extents(&self, glyph: &SvgGlyph<'_>) -> Option<GlyphExtents<f32>> {
        let rect = svg_glyph_image(self.0, glyph.glyph(), Color::BLACK)?.rect;
        let size = rect.size();
        Some(GlyphExtents {
            x_bearing: rect.min.x.to_pt() as f32,
            y_bearing: -rect.min.y.to_pt() as f32,
            width: size.x.to_pt() as f32,
            height: size.y.to_pt() as f32,
        })
    }
}

/// The color that a color glyph uses for the text color, given the text's
/// fill. Gradients and tilings use black.
pub fn context_color(fill: &Paint) -> Color {
    match fill {
        Paint::Solid(color) => color.clone(),
        _ => Color::BLACK,
    }
}

/// Converts a color to 8-bit sRGB components and alpha.
fn srgb_u8(color: &Color) -> [u8; 4] {
    let rgb = color.to_rgb();
    [rgb.red, rgb.green, rgb.blue, rgb.alpha]
        .map(|x| (x.clamp(0.0, 1.0) * 255.0).round() as u8)
}

/// A frame that can draw a glyph.
#[derive(Clone)]
pub struct GlyphFrame {
    pub upem: Abs,
    pub item: GlyphFrameItem,
}

impl GlyphFrame {
    /// The font unit square.
    pub fn size(&self) -> Size {
        Size::splat(self.upem)
    }
}

/// The glyph item that is drawn.
#[derive(Clone)]
pub enum GlyphFrameItem {
    /// A fallback rectangle.
    Tofu(Point, Shape),
    /// An image glyph.
    Image(Point, Image, Size),
    /// A COLR glyph, recorded in font units with the y axis pointing up, and
    /// the color it uses for the text color. It is shown in the area at the
    /// position with the size, which is the font's bounding box in frame
    /// coordinates.
    Colr(Point, Size, Arc<Recording>, Rgba),
}

impl GlyphFrameItem {
    /// The position of the glyph item inside the parent frame.
    pub fn pos(&self) -> Point {
        match *self {
            GlyphFrameItem::Tofu(pos, _) => pos,
            GlyphFrameItem::Image(pos, _, _) => pos,
            GlyphFrameItem::Colr(pos, ..) => pos,
        }
    }
}

/// Returns a frame representing a glyph, drawn with `color` as the text
/// color, or a fallback tofu frame.
///
/// Should only be called on glyphs for which [`should_outline`] returns false.
///
/// The glyphs are sized in font units, [`text.item.size`] is not taken into
/// account.
///
/// [`text.item.size`]: crate::text::TextItem::size
pub fn glyph_frame(
    font: &FontInstance,
    glyph_id: GlyphId,
    color: Color,
) -> Option<GlyphFrame> {
    if let Some((_, frame)) = draw_glyph(font, glyph_id, color) {
        return Some(frame);
    }

    // Generate a fallback tofu if the glyph couldn't be drawn, unless it is
    // the space glyph. Then, an empty frame does the job. (This happens for
    // some rare CBDT fonts, which don't define a bitmap for the space, but
    // also don't have a glyf or CFF table.)
    let upem = Abs::pt(font.units_per_em());
    let not_space = font.read().charmap().map_unicode(' ') != Some(glyph_id);
    not_space.then(|| draw_fallback_tofu(font, upem, glyph_id))
}

/// Tries to draw a glyph, from the first of its representations in
/// [`FRAME_SOURCES`] that can be drawn.
#[comemo::memoize]
fn draw_glyph(
    font: &FontInstance,
    glyph_id: GlyphId,
    color: Color,
) -> Option<(GlyphSource, GlyphFrame)> {
    let upem = Abs::pt(font.units_per_em());
    font.read().glyphs(glyph_id, FRAME_SOURCES, None).find_map(|glyph| {
        let source = glyph.source();
        let item = match glyph {
            Glyph::Bitmap(bitmap) => draw_raster_glyph(bitmap),
            Glyph::Color(glyph) => draw_colr_glyph(font, glyph, &color),
            Glyph::Svg(glyph) => {
                svg_glyph_image(font, glyph.glyph(), color.clone()).map(|svg| {
                    GlyphFrameItem::Image(svg.rect.min, svg.image, svg.rect.size())
                })
            }
            Glyph::Outline(_) => None,
        }?;
        Some((source, GlyphFrame { upem, item }))
    })
}

/// Draws a fallback tofu box with the advance width of the glyph.
fn draw_fallback_tofu(font: &FontInstance, upem: Abs, glyph_id: GlyphId) -> GlyphFrame {
    let advance = Abs::pt(font.read().glyph_metrics().h_advance_exact(glyph_id).to_f64());
    let inset = 0.15 * advance;
    let height = 0.7 * upem;
    let pos = Point::new(inset, upem - height);
    let size = Size::new(advance - inset * 2.0, height);
    let thickness = upem / 20.0;
    let stroke = FixedStroke { thickness, ..Default::default() };
    let shape = Geometry::Rect(size).stroked(stroke);
    GlyphFrame { upem, item: GlyphFrameItem::Tofu(pos, shape) }
}

/// Draws a raster glyph in a frame.
///
/// Supports only PNG images.
fn draw_raster_glyph(bitmap: BitmapGlyph) -> Option<GlyphFrameItem> {
    let Pixels::Png(data) = bitmap.pixels() else { return None };
    let data = Bytes::new(data.to_vec());
    let image = Image::plain(RasterImage::plain(data, ExchangeFormat::Png).ok()?);

    // Maps the image's pixels to font units, with the y axis pointing up.
    let ts = bitmap.transform();
    let position = Point::new(Abs::pt(ts.dx.into()), Abs::pt((-ts.dy).into()));
    let size = Size::new(
        Abs::pt(f64::from(ts.xx) * image.width()),
        Abs::pt(f64::from(-ts.yy) * image.height()),
    );
    Some(GlyphFrameItem::Image(position, image, size))
}

/// Draws a glyph from the COLR table into the frame.
fn draw_colr_glyph(
    font: &FontInstance,
    glyph: ColorGlyph,
    color: &Color,
) -> Option<GlyphFrameItem> {
    let recording = glyph.record(&RecordOptions::default()).ok()?;

    let bounds = font.read().metrics().bounds;
    let x_min = bounds.x_min.to_f64();
    let y_max = bounds.y_max.to_f64();
    let width = bounds.x_max.to_f64() - x_min;
    let height = y_max - bounds.y_min.to_f64();

    let [red, green, blue, alpha] = srgb_u8(color);
    let foreground = Rgba { red, green, blue, alpha: f32::from(alpha) / 255.0 };

    let position = Point::new(Abs::pt(x_min), Abs::pt(-y_max));
    let size = Size::new(Abs::pt(width), Abs::pt(height));
    Some(GlyphFrameItem::Colr(position, size, Arc::new(recording), foreground))
}

/// An SVG glyph prepared for drawing.
#[derive(Clone)]
struct SvgGlyphImage {
    image: Image,
    /// Where the image is drawn, in font units with the y axis pointing down.
    rect: Rect,
}

/// Prepares the SVG glyph of `glyph_id`, with `color` as the text color.
///
/// As the OpenType specification asks (and krilla and resvg do):
/// - The initial viewport is the em square. A `viewBox` of another size
///   scales the document uniformly into it.
/// - Only the element with the ID `glyph{id}` is drawn, if there is one, since
///   a document can hold several glyphs.
/// - `currentColor` is the text color.
#[comemo::memoize]
fn svg_glyph_image(
    font: &FontInstance,
    glyph_id: GlyphId,
    color: Color,
) -> Option<SvgGlyphImage> {
    let instance = font.read();
    let glyph = instance.svg_glyphs().get(glyph_id)?;
    let data = glyph.document();

    // Decompress SVGZ.
    let mut decoded = vec![];
    let data = if data.starts_with(&[0x1f, 0x8b]) {
        let mut decoder = flate2::read::GzDecoder::new(data);
        decoder.read_to_end(&mut decoded).ok()?;
        &decoded
    } else {
        data
    };

    let xml = str::from_utf8(data).ok()?;
    let xml = select_svg_glyph(xml, &glyph.element_id().to_string(), &color)?;
    let palette = instance.palettes().get(0);
    let xml = resolve_palette_vars(&xml, palette.map_or(&[], |palette| palette.colors()));
    let document = roxmltree::Document::parse(&xml).ok()?;

    let upem = font.units_per_em() as f32;
    let default_size = usvg::Size::from_wh(upem, upem)?;
    let opts = usvg::Options { default_size, ..Default::default() };
    let tree = usvg::Tree::from_xmltree(&document, &opts).ok()?;
    if !tree.root().has_children() {
        return None;
    }

    let has_view_box = document.root_element().attribute("viewBox").is_some();
    let scale = if has_view_box && tree.size() != default_size {
        f64::from((upem / tree.size().width()).min(upem / tree.size().height()))
    } else {
        1.0
    };

    let mut data = tree.to_string(&usvg::WriteOptions {
        indent: usvg::Indent::None,
        attributes_indent: usvg::Indent::None,
        ..Default::default()
    });

    // The SVG coordinates and the font coordinates are not the same: the Y axis
    // is mirrored. But the origin of the axes are the same (which means that
    // the horizontal axis in the SVG document corresponds to the baseline). See
    // the reference for more details:
    // https://learn.microsoft.com/en-us/typography/opentype/spec/svg#coordinate-systems-and-glyph-metrics
    //
    // Using this SVG directly can result in a cropped glyph. In order to avoid
    // clipping issues, we apply a translate transform so the top-left corner of
    // the bounding box (including strokes and filters) is moved into the
    // origin (0, 0) to make it fully fit into the view port defined by
    // `viewBox="0 0 width height"`, like a conventional SVG.
    let bbox = tree.root().layer_bounding_box();
    let view_box = Rect::new(
        Point::new(Abs::pt(bbox.left() as f64), Abs::pt(bbox.top() as f64)),
        Point::new(Abs::pt(bbox.right() as f64), Abs::pt(bbox.bottom() as f64)),
    );
    fixup_svg(&mut data, view_box);

    let image = Image::plain(SvgImage::new(Bytes::from_string(data)).ok()?);
    let rect = Rect::new(view_box.min * scale, view_box.max * scale);
    Some(SvgGlyphImage { image, rect })
}

/// Rewrites an SVG document so that it draws just the glyph element with the
/// given `id`, with `currentColor` defaulting to `color`.
///
/// As the OpenType specification requires, an element nested in the document
/// is drawn as if all content were in a `<defs>` element and the glyph element
/// was referenced by a `<use>` element: other glyphs aren't drawn, and the
/// glyph element's ancestors don't transform it or pass on their properties.
/// <https://learn.microsoft.com/en-us/typography/opentype/spec/svg#glyph-identifiers>
///
/// The text colour is set as the `color` attribute of the root element, unless
/// the root sets one itself, which then takes precedence as the specification
/// describes (an author style sheet would override it).
/// <https://learn.microsoft.com/en-us/typography/opentype/spec/svg#colors>
fn select_svg_glyph(xml: &str, id: &str, color: &Color) -> Option<String> {
    let document = roxmltree::Document::parse(xml).ok()?;
    let root = document.root_element();
    let range = root.range();

    // The root's start tag, up to its first child (or the whole element).
    let children = root.first_child().zip(root.last_child());
    let head_end = children.map_or(range.end, |(first, _)| first.range().start);
    let head = &xml[range.start..head_end];

    let mut out = String::with_capacity(xml.len() + 128);
    out.push_str(&xml[..range.start]);
    if root.has_attribute("color") {
        out.push_str(head);
    } else {
        // Insert the attribute after the tag name.
        let name_end = head
            .find(|c: char| c.is_whitespace() || c == '/' || c == '>')
            .unwrap_or(head.len());
        let [red, green, blue, _] = srgb_u8(color);
        out.push_str(&head[..name_end]);
        write!(out, " color=\"rgb({red}, {green}, {blue})\"").ok()?;
        out.push_str(&head[name_end..]);
    }

    let nested = root.attribute("id") != Some(id)
        && root.descendants().any(|node| node.attribute("id") == Some(id));
    match children {
        Some((first, last)) if nested => {
            let (start, end) = (first.range().start, last.range().end);
            out.push_str("<defs>");
            out.push_str(&xml[start..end]);
            write!(
                out,
                "</defs><use xmlns:xlink=\"http://www.w3.org/1999/xlink\" \
                 xlink:href=\"#{id}\"/>"
            )
            .ok()?;
            out.push_str(&xml[end..]);
        }
        // The root is the glyph element, or the document doesn't name it
        // (then it's drawn whole, as krilla and resvg do).
        _ => out.push_str(&xml[head_end..]),
    }
    Some(out)
}

/// Replaces the CSS variables that SVG glyphs use for palette colors, which
/// usvg doesn't support, with the colors of the `palette`.
///
/// `var(--colorN)` stands for the color at index `N` of the palette, and
/// `var(--colorN, fallback)` for the fallback where the palette has no such
/// color. Other variables keep their fallback, as no others are defined.
/// <https://learn.microsoft.com/en-us/typography/opentype/spec/svg#color-palettes>
fn resolve_palette_vars<'a>(
    xml: &'a str,
    palette: &[read_fonts::tables::cpal::ColorRecord],
) -> std::borrow::Cow<'a, str> {
    if !xml.contains("var(") {
        return xml.into();
    }

    let mut out = String::with_capacity(xml.len());
    let mut rest = xml;
    while let Some(start) = rest.find("var(") {
        out.push_str(&rest[..start]);
        let args = &rest[start + 4..];

        // Find the closing parenthesis, skipping nested ones in the fallback.
        let mut depth = 0;
        let Some(end) = args.find(|c| {
            match c {
                '(' => depth += 1,
                ')' if depth == 0 => return true,
                ')' => depth -= 1,
                _ => {}
            }
            false
        }) else {
            break;
        };

        let (name, fallback) = match args[..end].split_once(',') {
            Some((name, fallback)) => (name.trim(), Some(fallback.trim())),
            None => (args[..end].trim(), None),
        };
        let color = name
            .strip_prefix("--color")
            .filter(|index| !index.starts_with('0') || *index == "0")
            .and_then(|index| index.parse::<usize>().ok())
            .and_then(|index| palette.get(index));
        match (color, fallback) {
            (Some(color), _) => {
                let alpha = f32::from(color.alpha) / 255.0;
                let (r, g, b) = (color.red, color.green, color.blue);
                write!(out, "rgba({r}, {g}, {b}, {alpha})").ok();
            }
            (None, Some(fallback)) => out.push_str(fallback),
            (None, None) => out.push_str(&rest[start..=start + 4 + end]),
        }
        rest = &args[end + 1..];
    }
    out.push_str(rest);
    out.into()
}

/// Replace or insert the size attributes (viewBox, width and height), and
/// insert a group with a transform that translates the `viewBox` so that the
/// top-left point is at the origin (0, 0).
fn fixup_svg(svg: &mut String, view_box: Rect) {
    let mut viewbox_range = None;
    let mut width_range = None;
    let mut height_range = None;

    let mut s = unscanny::Scanner::new(svg);
    s.eat_until("<svg");
    s.expect("<svg");

    let svg_attr_start = s.cursor();

    while !s.eat_if('>') && !s.done() {
        s.eat_whitespace();
        let start = s.cursor();

        let attr_name = s.eat_until('=').trim();
        // Eat the equal sign and the quote.
        s.expect('=');
        s.eat_until('"');
        s.expect('"');

        while !s.eat_if('"') && !s.done() {
            s.eat();
        }

        match attr_name {
            "viewBox" => viewbox_range = Some(start..s.cursor()),
            "width" => width_range = Some(start..s.cursor()),
            "height" => height_range = Some(start..s.cursor()),
            _ => {}
        }
    }

    let svg_body_start = s.cursor();
    let Some(svg_body_end) = svg.rfind("</svg>") else {
        return;
    };

    svg.insert_str(svg_body_end, "</g>");
    svg.insert_str(
        svg_body_start,
        &format!(
            r#"<g transform="translate({} {})">"#,
            -view_box.min.x.to_pt(),
            -view_box.min.y.to_pt()
        ),
    );

    let size = view_box.size();
    let mut edits = [
        (
            viewbox_range,
            format!("viewBox=\"0 0 {} {}\"", size.x.to_pt(), size.y.to_pt(),),
        ),
        (width_range, format!("width=\"{}\"", size.x.to_pt())),
        (height_range, format!("height=\"{}\"", size.y.to_pt())),
    ];

    // Sort edits by ranges; missing ranges will be moved to the start.
    edits.sort_by_key(|(range, _)| range.clone().map(|r| r.start));

    // Replace or insert the attribute. Iterate in reverse, so the modifying the
    // string doesn't affect the ranges of the edits that are applied later on.
    for (range, str) in edits.into_iter().rev() {
        if let Some(range) = range {
            svg.replace_range(range, &str);
        } else {
            svg.insert_str(svg_attr_start, &str);
            svg.insert(svg_attr_start, ' ');
        }
    }
}

#[cfg(test)]
mod tests {
    use read_fonts::tables::cpal::ColorRecord;

    use super::resolve_palette_vars;

    #[test]
    fn test_resolve_palette_vars() {
        let palette = [ColorRecord { blue: 3, green: 2, red: 1, alpha: 255 }];
        let resolve = |xml| resolve_palette_vars(xml, &palette).into_owned();
        assert_eq!(resolve(r#"fill="red""#), r#"fill="red""#);
        assert_eq!(resolve("fill: var(--color0)"), "fill: rgba(1, 2, 3, 1)");
        assert_eq!(resolve("var(--color0, yellow)"), "rgba(1, 2, 3, 1)");
        assert_eq!(resolve("var(--color1, rgb(0, 0, 1)) x"), "rgb(0, 0, 1) x");
        assert_eq!(resolve("var(--color00, blue)"), "blue");
        assert_eq!(resolve("var(--other)"), "var(--other)");
        assert_eq!(resolve("var(--color0"), "var(--color0");
    }
}
