//! Drawing recorded COLR glyphs.

use read_fonts::model::glyph::color::{
    CompositeMode, Extend, GradientGeometry, Node, Paint, RecordedColor, Recording, Rgba,
};
use read_fonts::types::{Matrix, Point as FontPoint};
use std::sync::Arc;

use read_fonts::types::GlyphId;
use tiny_skia as sk;
use typst_library::layout::{Point, Size};
use typst_library::text::FontInstance;
use typst_library::text::color::{GlyphFrameItem, glyph_frame};
use typst_library::visualize::Color;

use crate::State;
use crate::text::WrappedPathBuilder;

/// The most pixels a COLR glyph is rasterized with to be cached. Larger glyphs
/// are painted directly, and only where they are on the canvas.
const MAX_CACHED_PIXELS: u32 = 512 * 512;

/// The subpixel positions per pixel that a cached COLR glyph is rasterized at.
/// A glyph is drawn at most `1 / (2 * SUBPIXELS)` pixels from its position.
const SUBPIXELS: f32 = 4.0;

/// Renders a recorded COLR glyph into the canvas.
///
/// The recording is in font units with the y axis pointing up, and the state
/// maps font units with the y axis pointing down. Only the area at `pos` with
/// `size` is shown, as in SVG export. The glyph frame was drawn for `font`,
/// `id` and `color`, which identify it for caching.
#[allow(clippy::too_many_arguments)]
pub fn render_colr_glyph(
    canvas: &mut sk::Pixmap,
    state: State,
    font: &FontInstance,
    id: GlyphId,
    color: &Color,
    pos: Point,
    size: Size,
    recording: &Recording,
    foreground: Rgba,
) -> Option<()> {
    let ts = state.transform.pre_scale(1.0, -1.0);
    let area = device_area(recording, pos, size, ts)?;

    if area.width().saturating_mul(area.height()) <= MAX_CACHED_PIXELS {
        // Rasterize at the transform's subpixel offset, so that the result can
        // be reused wherever the glyph is drawn at the same offset.
        let (x, y) = (ts.tx.floor(), ts.ty.floor());
        let snap = |v: f32| (v * SUBPIXELS).round() / SUBPIXELS;
        let key = [ts.sx, ts.ky, ts.kx, ts.sy, snap(ts.tx - x), snap(ts.ty - y)]
            .map(f32::to_bits);
        let glyph = rasterize(font, id, color.clone(), key)?;
        canvas.draw_pixmap(
            x as i32 + glyph.x,
            y as i32 + glyph.y,
            glyph.pixmap.as_ref(),
            &sk::PixmapPaint::default(),
            sk::Transform::identity(),
            state.mask,
        );
        return Some(());
    }

    let canvas_area = sk::IntRect::from_xywh(0, 0, canvas.width(), canvas.height())?;
    let area = area.intersect(&canvas_area)?;
    let pixmap = paint(recording, ts, area, foreground)?;
    canvas.draw_pixmap(
        area.x(),
        area.y(),
        pixmap.as_ref(),
        &sk::PixmapPaint::default(),
        sk::Transform::identity(),
        state.mask,
    );
    Some(())
}

/// A rasterized COLR glyph and where its top-left pixel is, relative to the
/// whole pixel of the transform's translation.
struct ColrBitmap {
    x: i32,
    y: i32,
    pixmap: sk::Pixmap,
}

/// Rasterizes the COLR glyph that `glyph_frame` draws for `font`, `id` and
/// `color`, with the transform `[sx, ky, kx, sy, tx, ty]` (as bits), whose
/// translation is the subpixel offset.
#[comemo::memoize]
fn rasterize(
    font: &FontInstance,
    id: GlyphId,
    color: Color,
    ts: [u32; 6],
) -> Option<Arc<ColrBitmap>> {
    let GlyphFrameItem::Colr(pos, size, recording, foreground) =
        glyph_frame(font, id, color)?.item
    else {
        return None;
    };
    let [sx, ky, kx, sy, tx, ty] = ts.map(f32::from_bits);
    let ts = sk::Transform::from_row(sx, ky, kx, sy, tx, ty);
    let area = device_area(&recording, pos, size, ts)?;
    let pixmap = paint(&recording, ts, area, foreground)?;
    Some(Arc::new(ColrBitmap { x: area.x(), y: area.y(), pixmap }))
}

/// The pixels that the visible part of a glyph covers under `ts`, which maps
/// font units to the device.
fn device_area(
    recording: &Recording,
    pos: Point,
    size: Size,
    ts: sk::Transform,
) -> Option<sk::IntRect> {
    let bounds = recording.bounds?;
    let bounds =
        sk::Rect::from_ltrb(bounds.x_min, bounds.y_min, bounds.x_max, bounds.y_max)?;
    let shown = sk::Rect::from_ltrb(
        pos.x.to_pt_f32(),
        -(pos.y + size.y).to_pt_f32(),
        (pos.x + size.x).to_pt_f32(),
        -pos.y.to_pt_f32(),
    )?;
    bounds.intersect(&shown)?.transform(ts)?.round_out()
}

/// Paints a recording into a pixmap that covers `area` of the device, where
/// `ts` maps font units to the device.
fn paint(
    recording: &Recording,
    ts: sk::Transform,
    area: sk::IntRect,
    foreground: Rgba,
) -> Option<sk::Pixmap> {
    let bounds = recording.bounds?;
    let bounds =
        sk::Rect::from_ltrb(bounds.x_min, bounds.y_min, bounds.x_max, bounds.y_max)?;
    let painter = Painter {
        width: area.width(),
        height: area.height(),
        ts: ts.post_translate(-area.x() as f32, -area.y() as f32),
        // Fills outside every clip extend past the glyph's bounds, so that
        // their own anti-aliased edges don't show where the glyph reaches its
        // bounds.
        cover: bounds.outset(bounds.width().max(1.0), bounds.height().max(1.0))?,
        foreground,
    };
    let mut pixmap = painter.layer()?;
    painter.nodes(&mut pixmap, &recording.nodes, None);
    Some(pixmap)
}

/// Paints the nodes of a recording into pixmaps of one size.
struct Painter {
    width: u32,
    height: u32,
    /// Maps font units to the pixmaps.
    ts: sk::Transform,
    /// A rectangle that a fill outside every clip covers, in font units.
    cover: sk::Rect,
    /// The color used for the text color.
    foreground: Rgba,
}

impl Painter {
    /// Creates a new, transparent layer.
    fn layer(&self) -> Option<sk::Pixmap> {
        sk::Pixmap::new(self.width, self.height)
    }

    fn nodes(&self, pixmap: &mut sk::Pixmap, nodes: &[Node], clip: Option<&sk::Mask>) {
        for node in nodes {
            self.node(pixmap, node, clip);
        }
    }

    fn node(&self, pixmap: &mut sk::Pixmap, node: &Node, clip: Option<&sk::Mask>) {
        match node {
            Node::Fill { paint, transform } => {
                if let Some(paint) = to_sk_paint(paint, *transform, self.foreground) {
                    pixmap.fill_rect(self.cover, &paint, self.ts, clip);
                }
            }
            Node::Clip { clip: path, children } => {
                // An empty path clips everything away.
                let mut builder = WrappedPathBuilder(sk::PathBuilder::new());
                for element in path.path.iter() {
                    element.apply(&mut builder);
                }
                let Some(path) = builder
                    .0
                    .finish()
                    .and_then(|p| p.transform(to_sk_transform(path.transform)))
                else {
                    return;
                };

                // A single fill is painted in the shape of the clip.
                if let [Node::Fill { paint, transform }] = children.as_slice() {
                    if let Some(paint) = to_sk_paint(paint, *transform, self.foreground) {
                        let rule = sk::FillRule::Winding;
                        pixmap.fill_path(&path, &paint, rule, self.ts, clip);
                    }
                    return;
                }

                let mask = match clip {
                    Some(clip) => {
                        let mut mask = clip.clone();
                        mask.intersect_path(&path, sk::FillRule::Winding, true, self.ts);
                        mask
                    }
                    None => {
                        let Some(mut mask) = sk::Mask::new(self.width, self.height)
                        else {
                            return;
                        };
                        mask.fill_path(&path, sk::FillRule::Winding, true, self.ts);
                        mask
                    }
                };
                self.nodes(pixmap, children, Some(&mask));
            }
            Node::Layer { mode, children } => {
                let Some(mut layer) = self.layer() else { return };
                self.nodes(&mut layer, children, None);
                composite(pixmap, &layer, *mode, clip);
            }
            Node::Composite { source, mode, backdrop } => {
                let (Some(mut backdrop_layer), Some(mut source_layer)) =
                    (self.layer(), self.layer())
                else {
                    return;
                };
                self.nodes(&mut backdrop_layer, backdrop, None);
                self.nodes(&mut source_layer, source, None);
                composite(&mut backdrop_layer, &source_layer, *mode, None);
                composite(pixmap, &backdrop_layer, CompositeMode::SrcOver, clip);
            }
        }
    }
}

/// Composites `source` onto `backdrop` with `mode`, within `clip`.
fn composite(
    backdrop: &mut sk::Pixmap,
    source: &sk::Pixmap,
    mode: CompositeMode,
    clip: Option<&sk::Mask>,
) {
    let paint = sk::PixmapPaint {
        blend_mode: to_sk_blend_mode(mode),
        ..Default::default()
    };
    backdrop.draw_pixmap(0, 0, source.as_ref(), &paint, sk::Transform::identity(), clip);
}

/// Converts a paint whose geometry is under `transform`, in font units.
fn to_sk_paint(
    paint: &Paint,
    transform: Matrix<f32>,
    foreground: Rgba,
) -> Option<sk::Paint<'static>> {
    let shader = match paint {
        Paint::Solid(color) => sk::Shader::SolidColor(to_sk_color(*color, foreground)),
        Paint::Gradient(gradient) => {
            let stops = gradient
                .stops
                .iter()
                .map(|stop| {
                    sk::GradientStop::new(
                        stop.offset,
                        to_sk_color(stop.color, foreground),
                    )
                })
                .collect();
            let mode = match gradient.extend {
                Extend::Repeat => sk::SpreadMode::Repeat,
                Extend::Reflect => sk::SpreadMode::Reflect,
                _ => sk::SpreadMode::Pad,
            };
            let ts = to_sk_transform(transform);
            match gradient.geometry {
                GradientGeometry::Linear { p0, p1 } => sk::LinearGradient::new(
                    to_sk_point(p0),
                    to_sk_point(p1),
                    stops,
                    mode,
                    ts,
                )?,
                GradientGeometry::Radial { c0, r0, c1, r1 } => sk::RadialGradient::new(
                    to_sk_point(c0),
                    r0,
                    to_sk_point(c1),
                    r1,
                    stops,
                    mode,
                    ts,
                )?,
                GradientGeometry::Sweep { center, start_angle, end_angle }
                    if mode == sk::SpreadMode::Pad =>
                {
                    let colors: Vec<_> = gradient
                        .stops
                        .iter()
                        .map(|stop| (stop.offset, to_sk_color(stop.color, foreground)))
                        .collect();
                    sk::SweepGradient::new(
                        to_sk_point(center),
                        0.0,
                        360.0,
                        full_turn_stops(start_angle, end_angle, &colors)?,
                        mode,
                        ts,
                    )?
                }
                GradientGeometry::Sweep { center, start_angle, end_angle } => {
                    sk::SweepGradient::new(
                        to_sk_point(center),
                        start_angle,
                        end_angle,
                        stops,
                        mode,
                        ts,
                    )?
                }
            }
        }
    };
    Some(sk::Paint { shader, anti_alias: true, ..Default::default() })
}

/// The stops of a padded sweep from `start` to `end` degrees, spread over
/// the full turn from 0 to 360 degrees, the only angles that are painted.
///
/// tiny-skia pads a sweep past its end angle with the first stop at offset 1
/// rather than the last one, which paints the wrong color after a hard stop at
/// the end (and so for every sweep whose angles coincide, which it turns into
/// one). Covering the full turn leaves nothing to pad.
fn full_turn_stops(
    start: f32,
    end: f32,
    stops: &[(f32, sk::Color)],
) -> Option<Vec<sk::GradientStop>> {
    let turns: Vec<_> = stops
        .iter()
        .map(|&(offset, color)| ((start + offset * (end - start)) / 360.0, color))
        .collect();
    let (first, last) = (turns.first()?, turns.last()?);

    // The color line at `t` turns, padded.
    let color_at = |t: f32| {
        if t < first.0 {
            return first.1;
        }
        if t > last.0 {
            return last.1;
        }
        let i = turns.windows(2).position(|pair| t <= pair[1].0).unwrap_or(0);
        let ((t0, c0), (t1, c1)) = (turns[i], turns[(i + 1).min(turns.len() - 1)]);
        let f = if t1 > t0 { (t - t0) / (t1 - t0) } else { 1.0 };
        let mix = |a: f32, b: f32| a + (b - a) * f;
        sk::Color::from_rgba(
            mix(c0.red(), c1.red()),
            mix(c0.green(), c1.green()),
            mix(c0.blue(), c1.blue()),
            mix(c0.alpha(), c1.alpha()),
        )
        .unwrap_or(c1)
    };

    let mut out = vec![sk::GradientStop::new(0.0, color_at(0.0))];
    out.extend(
        turns
            .iter()
            .filter(|(t, _)| *t > 0.0 && *t < 1.0)
            .map(|&(t, color)| sk::GradientStop::new(t, color)),
    );
    out.push(sk::GradientStop::new(1.0, color_at(1.0)));
    Some(out)
}

fn to_sk_color(color: RecordedColor, foreground: Rgba) -> sk::Color {
    let color = color.resolve(foreground);
    sk::Color::from_rgba8(
        color.red,
        color.green,
        color.blue,
        (color.alpha.clamp(0.0, 1.0) * 255.0).round() as u8,
    )
}

fn to_sk_point(point: FontPoint<f32>) -> sk::Point {
    sk::Point::from_xy(point.x, point.y)
}

fn to_sk_transform(ts: Matrix<f32>) -> sk::Transform {
    sk::Transform::from_row(ts.xx, ts.yx, ts.xy, ts.yy, ts.dx, ts.dy)
}

fn to_sk_blend_mode(mode: CompositeMode) -> sk::BlendMode {
    use sk::BlendMode as B;
    match mode {
        CompositeMode::Clear => B::Clear,
        CompositeMode::Src => B::Source,
        CompositeMode::Dest => B::Destination,
        CompositeMode::SrcOver => B::SourceOver,
        CompositeMode::DestOver => B::DestinationOver,
        CompositeMode::SrcIn => B::SourceIn,
        CompositeMode::DestIn => B::DestinationIn,
        CompositeMode::SrcOut => B::SourceOut,
        CompositeMode::DestOut => B::DestinationOut,
        CompositeMode::SrcAtop => B::SourceAtop,
        CompositeMode::DestAtop => B::DestinationAtop,
        CompositeMode::Xor => B::Xor,
        CompositeMode::Plus => B::Plus,
        CompositeMode::Screen => B::Screen,
        CompositeMode::Overlay => B::Overlay,
        CompositeMode::Darken => B::Darken,
        CompositeMode::Lighten => B::Lighten,
        CompositeMode::ColorDodge => B::ColorDodge,
        CompositeMode::ColorBurn => B::ColorBurn,
        CompositeMode::HardLight => B::HardLight,
        CompositeMode::SoftLight => B::SoftLight,
        CompositeMode::Difference => B::Difference,
        CompositeMode::Exclusion => B::Exclusion,
        CompositeMode::Multiply => B::Multiply,
        CompositeMode::HslHue => B::Hue,
        CompositeMode::HslSaturation => B::Saturation,
        CompositeMode::HslColor => B::Color,
        CompositeMode::HslLuminosity => B::Luminosity,
        _ => B::SourceOver,
    }
}
