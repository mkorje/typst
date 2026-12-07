//! Writing recorded COLR glyphs as SVG images.
//!
//! SVG can express most of COLR with masks and blend modes. The Porter-Duff
//! composite modes are written as in HarfBuzz's SVG backend
//! (`hb-vector-paint-svg.cc`), and sweep gradients as wedges of one color, as
//! there as well.

use std::collections::HashMap;
use std::f32::consts::PI;

use read_fonts::model::glyph::color::{
    CompositeMode, Extend, Gradient, GradientGeometry, Node, Paint, Recording, Rgba,
};
use read_fonts::model::glyph::outline::{PathElement, SvgSink};
use read_fonts::types::{BoundingBox, Matrix};
use typst_library::foundations::Bytes;
use typst_library::layout::{Point, Size};
use typst_library::visualize::{Image, SvgImage};
use xmlwriter::XmlWriter;

/// Converts a recorded COLR glyph into an SVG image that shows the area at
/// `pos` with `size`, in frame coordinates.
pub fn colr_image(
    recording: &Recording,
    foreground: Rgba,
    pos: Point,
    size: Size,
) -> Option<Image> {
    let svg = colr_glyph_to_svg(
        recording,
        foreground,
        pos.x.to_pt(),
        -pos.y.to_pt(),
        size.x.to_pt(),
        size.y.to_pt(),
    );
    Some(Image::plain(SvgImage::new(Bytes::from_string(svg)).ok()?))
}

/// Writes a recorded COLR glyph as an SVG file that shows the area from
/// `x_min` to `x_min + width` and from `y_max - height` to `y_max`, in font
/// units.
fn colr_glyph_to_svg(
    recording: &Recording,
    foreground: Rgba,
    x_min: f64,
    y_max: f64,
    width: f64,
    height: f64,
) -> String {
    let mut svg = XmlWriter::new(xmlwriter::Options::default());
    svg.start_element("svg");
    svg.write_attribute("xmlns", "http://www.w3.org/2000/svg");
    svg.write_attribute("xmlns:xlink", "http://www.w3.org/1999/xlink");
    svg.write_attribute("width", &width);
    svg.write_attribute("height", &height);
    svg.write_attribute_fmt("viewBox", format_args!("0 0 {width} {height}"));

    svg.start_element("g");
    svg.write_attribute_fmt(
        "transform",
        format_args!("matrix(1 0 0 -1 0 0) matrix(1 0 0 1 {} {})", -x_min, -y_max),
    );
    if let Some(bounds) = recording.bounds {
        let mut painter = GlyphPainter {
            svg: &mut svg,
            cover: cover(bounds),
            foreground,
            paths: HashMap::new(),
            next_id: 1,
        };
        painter.nodes(&recording.nodes);
    }
    svg.end_element();

    svg.end_document()
}

/// Returns a rectangle that covers `bounds` with room to spare.
///
/// A fill outside every clip, and the region of a mask, cover the glyph. They
/// extend past its bounds, so that their own anti-aliased edges don't show
/// where the glyph reaches its bounds.
fn cover(bounds: BoundingBox<f32>) -> BoundingBox<f32> {
    let dx = (bounds.x_max - bounds.x_min).max(1.0);
    let dy = (bounds.y_max - bounds.y_min).max(1.0);
    BoundingBox {
        x_min: bounds.x_min - dx,
        y_min: bounds.y_min - dy,
        x_max: bounds.x_max + dx,
        y_max: bounds.y_max + dy,
    }
}

/// Writes the nodes of a recorded COLR glyph as SVG.
struct GlyphPainter<'a> {
    svg: &'a mut XmlWriter,
    /// A rectangle that covers the glyph; see [`cover`].
    cover: BoundingBox<f32>,
    /// The color used for the text color.
    foreground: Rgba,
    /// The IDs of the clip paths written so far, by their address. Clips of
    /// the same outline share it.
    paths: HashMap<*const PathElement, String>,
    /// The number of the next element with an ID.
    next_id: usize,
}

impl GlyphPainter<'_> {
    fn nodes(&mut self, nodes: &[Node]) {
        for node in nodes {
            self.node(node);
        }
    }

    fn node(&mut self, node: &Node) {
        match node {
            Node::Fill { paint, transform } => self.fill(paint, *transform),
            Node::Clip { clip, children } => {
                let path = self.path(&clip.path);
                // A single solid fill is painted in the shape of the clip.
                if let [Node::Fill { paint: Paint::Solid(color), .. }] =
                    children.as_slice()
                {
                    let color = color.resolve(self.foreground);
                    self.svg.start_element("use");
                    self.svg.write_attribute_fmt("xlink:href", format_args!("#{path}"));
                    write_transform_attribute(self.svg, "transform", clip.transform);
                    write_color_attribute(self.svg, "fill", color);
                    self.svg.write_attribute("fill-opacity", &color.alpha);
                    self.svg.end_element();
                    return;
                }

                let id = self.id("cp");
                self.svg.start_element("clipPath");
                self.svg.write_attribute("id", &id);
                self.svg.start_element("use");
                self.svg.write_attribute_fmt("xlink:href", format_args!("#{path}"));
                write_transform_attribute(self.svg, "transform", clip.transform);
                self.svg.end_element();
                self.svg.end_element();

                self.svg.start_element("g");
                self.svg.write_attribute_fmt("clip-path", format_args!("url(#{id})"));
                self.nodes(children);
                self.svg.end_element();
            }
            Node::Layer { mode, children } => {
                // Layers other than composites are painted source-over.
                let mode = blend_mode(*mode).unwrap_or("normal");
                self.group(mode, |painter| painter.nodes(children));
            }
            Node::Composite { source, mode, backdrop } => {
                self.composite(source, *mode, backdrop);
            }
        }
    }

    /// Composites `source` onto `backdrop`. The Porter-Duff modes keep, drop,
    /// reorder or mask the two, as in HarfBuzz:
    ///
    /// | Mode | Written as |
    /// |---|---|
    /// | `Clear` | nothing |
    /// | `Src` / `Dest` | the source / the backdrop |
    /// | `SrcOver` / `DestOver` | both, in that order / reversed |
    /// | `SrcIn` / `DestIn` | one masked by the other's alpha |
    /// | `SrcOut` / `DestOut` | one masked by the inverse of the other's alpha |
    /// | `SrcAtop` | `DestOut` plus `SrcIn` |
    /// | `DestAtop` | `SrcOut` plus `DestIn` |
    /// | `Xor` | `DestOut` plus `SrcOut` |
    ///
    /// The two parts of the last three are added (`plus-lighter`), since
    /// painting one over the other would let the upper hide the lower where
    /// both are partly transparent.
    fn composite(&mut self, source: &[Node], mode: CompositeMode, backdrop: &[Node]) {
        match mode {
            CompositeMode::Clear => {}
            CompositeMode::Src => self.group("normal", |p| p.nodes(source)),
            CompositeMode::Dest => self.group("normal", |p| p.nodes(backdrop)),
            CompositeMode::SrcOver => self.group("normal", |p| {
                p.nodes(backdrop);
                p.nodes(source);
            }),
            CompositeMode::DestOver => self.group("normal", |p| {
                p.nodes(source);
                p.nodes(backdrop);
            }),
            CompositeMode::SrcIn => self.masked(source, backdrop, false),
            CompositeMode::DestIn => self.masked(backdrop, source, false),
            CompositeMode::SrcOut => self.masked(source, backdrop, true),
            CompositeMode::DestOut => self.masked(backdrop, source, true),
            CompositeMode::SrcAtop | CompositeMode::DestAtop | CompositeMode::Xor
                if !affords_twice(source, backdrop) =>
            {
                // Using both sides twice at every level of nesting makes a
                // viewer's work double with each level. Past a budget, write
                // the mode nearest to them that uses each side once, as
                // HarfBuzz does.
                let mode = match mode {
                    CompositeMode::DestAtop => CompositeMode::DestOver,
                    _ => CompositeMode::SrcOver,
                };
                self.composite(source, mode, backdrop);
            }
            CompositeMode::SrcAtop | CompositeMode::DestAtop | CompositeMode::Xor => {
                // Each side is used twice, so it is defined once.
                let source = self.define(source);
                let backdrop = self.define(backdrop);
                let (lower, upper) = match mode {
                    CompositeMode::DestAtop => (&source, &backdrop),
                    _ => (&backdrop, &source),
                };
                let xor = mode == CompositeMode::Xor;
                self.group("normal", |p| {
                    // The lower side out of the upper one.
                    let mask = p.mask(|p| p.use_group(upper), true);
                    p.masked_by(&mask, None, |p| p.use_group(lower));
                    // The upper side in the lower one, or out of it for `Xor`.
                    let mask = p.mask(|p| p.use_group(lower), xor);
                    p.masked_by(&mask, Some(PLUS), |p| p.use_group(upper));
                });
            }
            CompositeMode::Plus => self.group("normal", |p| {
                p.nodes(backdrop);
                p.group(PLUS, |p| p.nodes(source));
            }),
            _ => self.group("normal", |p| {
                p.nodes(backdrop);
                match blend_mode(mode) {
                    Some(mode) => p.group(mode, |p| p.nodes(source)),
                    None => p.nodes(source),
                }
            }),
        }
    }

    /// Returns a new element ID with the given prefix.
    fn id(&mut self, prefix: &str) -> String {
        let id = format!("{prefix}{}", self.next_id);
        self.next_id += 1;
        id
    }

    /// Returns the ID of a clip path, writing it the first time.
    fn path(&mut self, path: &std::sync::Arc<[PathElement]>) -> String {
        let key = path.as_ptr();
        if let Some(id) = self.paths.get(&key) {
            return id.clone();
        }
        let id = self.id("p");
        let mut sink = SvgSink::new();
        for element in path.iter() {
            element.apply(&mut sink);
        }
        let data: String = sink.into();
        self.svg.start_element("defs");
        self.svg.start_element("path");
        self.svg.write_attribute("id", &id);
        self.svg.write_attribute("d", &data);
        self.svg.end_element();
        self.svg.end_element();
        self.paths.insert(key, id.clone());
        id
    }

    /// Paints into an isolated group that is blended with `mode`.
    fn group(&mut self, mode: &str, f: impl FnOnce(&mut Self)) {
        self.svg.start_element("g");
        self.svg.write_attribute_fmt(
            "style",
            format_args!("mix-blend-mode: {mode}; isolation: isolate"),
        );
        f(self);
        self.svg.end_element();
    }

    /// Defines `nodes` as an isolated group to use later, and returns its ID.
    fn define(&mut self, nodes: &[Node]) -> String {
        let id = self.id("g");
        self.svg.start_element("defs");
        self.svg.start_element("g");
        self.svg.write_attribute("id", &id);
        self.svg.write_attribute("style", "isolation: isolate");
        self.nodes(nodes);
        self.svg.end_element();
        self.svg.end_element();
        id
    }

    /// Uses a group defined by [`define`](Self::define).
    fn use_group(&mut self, id: &str) {
        self.svg.start_element("use");
        self.svg.write_attribute_fmt("xlink:href", format_args!("#{id}"));
        self.svg.end_element();
    }

    /// Paints `visible` masked by the alpha of `mask`, or its inverse.
    fn masked(&mut self, visible: &[Node], mask: &[Node], inverse: bool) {
        let mask = self.mask(|p| p.nodes(mask), inverse);
        self.masked_by(&mask, None, |p| p.nodes(visible));
    }

    /// Paints what `f` paints through the mask `mask`, blended with `mode`.
    fn masked_by(&mut self, mask: &str, mode: Option<&str>, f: impl FnOnce(&mut Self)) {
        self.svg.start_element("g");
        self.svg.write_attribute_fmt("mask", format_args!("url(#{mask})"));
        if let Some(mode) = mode {
            self.svg
                .write_attribute_fmt("style", format_args!("mix-blend-mode: {mode}"));
        }
        f(self);
        self.svg.end_element();
    }

    /// Defines a mask that is the alpha of what `f` paints, or one minus it,
    /// and returns its ID.
    ///
    /// As in HarfBuzz, the alpha comes from a mask of mask type alpha, which
    /// is put on a rectangle in a luminance mask: white through it, or for
    /// the inverse, black through it over white. An alpha mask can't be
    /// inverted directly.
    fn mask(&mut self, f: impl FnOnce(&mut Self), inverse: bool) -> String {
        let alpha = self.id("m");
        self.svg.start_element("mask");
        self.svg.write_attribute("id", &alpha);
        self.svg.write_attribute("mask-type", "alpha");
        self.write_mask_region();
        f(self);
        self.svg.end_element();

        let id = self.id("m");
        self.svg.start_element("mask");
        self.svg.write_attribute("id", &id);
        self.write_mask_region();
        if inverse {
            self.write_cover_rect();
            self.svg.write_attribute("fill", "#FFF");
            self.svg.end_element();
        }
        self.write_cover_rect();
        if !inverse {
            self.svg.write_attribute("fill", "#FFF");
        }
        self.svg.write_attribute_fmt("mask", format_args!("url(#{alpha})"));
        self.svg.end_element();
        self.svg.end_element();
        id
    }

    /// Writes the region of a mask: the covering rectangle.
    fn write_mask_region(&mut self) {
        let BoundingBox { x_min, y_min, x_max, y_max } = self.cover;
        self.svg.write_attribute("maskUnits", "userSpaceOnUse");
        self.svg.write_attribute("x", &x_min);
        self.svg.write_attribute("y", &y_min);
        self.svg.write_attribute("width", &(x_max - x_min));
        self.svg.write_attribute("height", &(y_max - y_min));
    }

    /// Starts a `rect` element covering the glyph, left open for attributes.
    fn write_cover_rect(&mut self) {
        let BoundingBox { x_min, y_min, x_max, y_max } = self.cover;
        self.svg.start_element("rect");
        self.svg.write_attribute("x", &x_min);
        self.svg.write_attribute("y", &y_min);
        self.svg.write_attribute("width", &(x_max - x_min));
        self.svg.write_attribute("height", &(y_max - y_min));
    }

    /// Fills the enclosing clips with `paint`, whose geometry is under
    /// `transform`.
    fn fill(&mut self, paint: &Paint, transform: Matrix<f32>) {
        let gradient = match paint {
            Paint::Solid(color) => {
                let color = color.resolve(self.foreground);
                self.write_cover_rect();
                write_color_attribute(self.svg, "fill", color);
                self.svg.write_attribute("fill-opacity", &color.alpha);
                self.svg.end_element();
                return;
            }
            Paint::Gradient(gradient) => gradient,
        };

        let id = match gradient.geometry {
            GradientGeometry::Linear { p0, p1 } => {
                let id = self.id("lg");
                self.svg.start_element("linearGradient");
                self.svg.write_attribute("id", &id);
                self.svg.write_attribute("x1", &p0.x);
                self.svg.write_attribute("y1", &p0.y);
                self.svg.write_attribute("x2", &p1.x);
                self.svg.write_attribute("y2", &p1.y);
                id
            }
            GradientGeometry::Radial { c0, r0, c1, r1 } => {
                let id = self.id("rg");
                self.svg.start_element("radialGradient");
                self.svg.write_attribute("id", &id);
                self.svg.write_attribute("cx", &c1.x);
                self.svg.write_attribute("cy", &c1.y);
                self.svg.write_attribute("r", &r1);
                self.svg.write_attribute("fr", &r0);
                self.svg.write_attribute("fx", &c0.x);
                self.svg.write_attribute("fy", &c0.y);
                id
            }
            GradientGeometry::Sweep { .. } => {
                self.sweep(gradient, transform);
                return;
            }
        };
        self.svg.write_attribute("gradientUnits", &"userSpaceOnUse");
        write_spread_method_attribute(self.svg, gradient.extend);
        write_transform_attribute(self.svg, "gradientTransform", transform);
        for stop in &gradient.stops {
            let color = stop.color.resolve(self.foreground);
            self.svg.start_element("stop");
            self.svg.write_attribute("offset", &stop.offset);
            write_color_attribute(self.svg, "stop-color", color);
            self.svg.write_attribute("stop-opacity", &color.alpha);
            self.svg.end_element();
        }
        self.svg.end_element();

        self.write_cover_rect();
        self.svg.write_attribute_fmt("fill", format_args!("url(#{id})"));
        self.svg.end_element();
    }

    /// Paints a sweep gradient as wedges of one color, which SVG has no
    /// gradient for. As in HarfBuzz, the wedges are tiled from the color line
    /// within 0 to 360 degrees.
    fn sweep(&mut self, gradient: &Gradient, transform: Matrix<f32>) {
        let GradientGeometry::Sweep { center, start_angle, end_angle } =
            gradient.geometry
        else {
            return;
        };
        let Some(inverse) = invert(transform) else { return };

        // The wedges reach the corners of the covering rectangle.
        let BoundingBox { x_min, y_min, x_max, y_max } = self.cover;
        let radius = [(x_min, y_min), (x_max, y_min), (x_min, y_max), (x_max, y_max)]
            .into_iter()
            .map(|(x, y)| {
                let (x, y) = apply(inverse, x, y);
                libm::hypotf(x - center.x, y - center.y)
            })
            .fold(0.0, f32::max);

        let stops: Vec<_> = gradient
            .stops
            .iter()
            .map(|stop| (stop.offset, stop.color.resolve(self.foreground)))
            .collect();

        self.svg.start_element("g");
        write_transform_attribute(self.svg, "transform", transform);
        // Anti-aliased one by one, each wedge would let what is under it show
        // through along its edges.
        self.svg.write_attribute("shape-rendering", "crispEdges");
        for (a0, c0, a1, c1) in
            sweep_tiles(start_angle, end_angle, &stops, gradient.extend)
        {
            self.sweep_patch(center.x, center.y, radius, a0, c0, a1, c1);
        }
        self.svg.end_element();
    }

    /// Writes the wedges for the angles from `a0` to `a1` (in degrees), as
    /// HarfBuzz's `hb_vector_svg_add_sweep_patch`.
    #[allow(clippy::too_many_arguments)]
    fn sweep_patch(
        &mut self,
        cx: f32,
        cy: f32,
        radius: f32,
        a0: f32,
        c0: Rgba,
        a1: f32,
        c1: Rgba,
    ) {
        // A wedge is no wider than `MAX_ANGLE`, so that its far side stays
        // near the circle, and no narrower than `MIN_ANGLE`. Between those,
        // there are as many wedges as it takes for neighbors to be
        // `COLOR_STEP` apart.
        const MAX_ANGLE: f32 = PI / 16.0;
        const MIN_ANGLE: f32 = PI / 360.0;
        const COLOR_STEP: f32 = 4.0 / 255.0;

        let (a0, a1) = (a0.to_radians(), a1.to_radians());
        let span = (a1 - a0).abs();
        if !(span > 0.0 && span < 7.0) {
            return;
        }
        let channels = |c: Rgba| {
            [
                f32::from(c.red) / 255.0,
                f32::from(c.green) / 255.0,
                f32::from(c.blue) / 255.0,
                c.alpha,
            ]
        };
        let (k0, k1) = (channels(c0), channels(c1));
        let dc = (0..4).map(|i| (k1[i] - k0[i]).abs()).fold(0.0, f32::max);
        let splits = ((span / MAX_ANGLE).ceil() as usize)
            .max(((dc / COLOR_STEP).ceil() as usize).min((span / MIN_ANGLE) as usize))
            .max(1);

        // The far side of the widest wedge touches the circle.
        let radius = radius / libm::cosf(MAX_ANGLE / 2.0);
        let at = |angle: f32| {
            (cx + radius * libm::cosf(angle), cy + radius * libm::sinf(angle))
        };
        let opaque = c0.alpha >= 1.0 && c1.alpha >= 1.0;
        let lerp =
            |t: f32| -> [f32; 4] { std::array::from_fn(|i| k0[i] + (k1[i] - k0[i]) * t) };

        let mut p0 = at(a0);
        let mut color0 = k0;
        for i in 0..splits {
            let k = (i + 1) as f32 / splits as f32;
            let angle1 = a0 + (a1 - a0) * k;
            let color1 = lerp(k);
            let p1 = at(angle1);
            let mid: [f32; 4] = std::array::from_fn(|j| (color0[j] + color1[j]) / 2.0);

            let mut d = format!("M {cx} {cy} L {} {} L {} {}", p0.0, p0.1, p1.0, p1.1);
            // An opaque wedge reaches under the next one, for viewers that
            // anti-alias the wedges anyway.
            if opaque && i + 1 < splits {
                let p2 = at(a0 + (a1 - a0) * (i + 2) as f32 / splits as f32);
                d.push_str(&format!(" L {} {}", p2.0, p2.1));
            }
            d.push_str(" Z");

            let to_u8 = |x: f32| (x.clamp(0.0, 1.0) * 255.0).round() as u8;
            let color = Rgba {
                red: to_u8(mid[0]),
                green: to_u8(mid[1]),
                blue: to_u8(mid[2]),
                alpha: mid[3],
            };
            self.svg.start_element("path");
            self.svg.write_attribute("d", &d);
            write_color_attribute(self.svg, "fill", color);
            self.svg.write_attribute("fill-opacity", &color.alpha);
            self.svg.end_element();

            p0 = p1;
            color0 = color1;
        }
    }
}

/// The most nodes a viewer is to render for a glyph, counting nodes that are
/// used more than once each time. Plays the role of HarfBuzz's
/// `HB_VECTOR_MAX_DOCUMENT_SIZE` for what a viewer renders.
const MAX_RENDERED_NODES: u64 = 1 << 12;

/// Whether `source` and `backdrop` can each be used twice within
/// [`MAX_RENDERED_NODES`].
fn affords_twice(source: &[Node], backdrop: &[Node]) -> bool {
    twice_fits(rendered(source), rendered(backdrop))
}

/// Whether sides that render `source` and `backdrop` nodes fit within
/// [`MAX_RENDERED_NODES`] when each is used twice.
fn twice_fits(source: u64, backdrop: u64) -> bool {
    source.saturating_add(backdrop).saturating_mul(2) <= MAX_RENDERED_NODES
}

/// The number of nodes a viewer renders for `nodes`, as the writer writes
/// them. Visits each node once.
fn rendered(nodes: &[Node]) -> u64 {
    nodes
        .iter()
        .map(|node| match node {
            Node::Fill { .. } => 1,
            Node::Clip { children, .. } | Node::Layer { children, .. } => {
                rendered(children).saturating_add(1)
            }
            Node::Composite { source, mode, backdrop } => {
                let (source, backdrop) = (rendered(source), rendered(backdrop));
                let twice = matches!(
                    mode,
                    CompositeMode::SrcAtop | CompositeMode::DestAtop | CompositeMode::Xor
                ) && twice_fits(source, backdrop);
                source
                    .saturating_add(backdrop)
                    .saturating_mul(if twice { 2 } else { 1 })
                    .saturating_add(1)
            }
        })
        .fold(0, u64::saturating_add)
}

/// The most tiles a sweep gradient is split into, as in HarfBuzz
/// (`HB_PAINT_MAX_SWEEP_TILES`).
const MAX_SWEEP_TILES: usize = 4096;

/// Splits a sweep gradient's color line into tiles within 0 to 360 degrees,
/// as HarfBuzz's `hb_paint_sweep_gradient_tiles`. Each tile goes from an
/// angle and color to another. `start` is at most `end`, and the stops are
/// sorted.
fn sweep_tiles(
    start: f32,
    end: f32,
    stops: &[(f32, Rgba)],
    extend: Extend,
) -> Vec<SweepTile> {
    let mut tiles = vec![];
    let (Some(&(_, first)), Some(&(_, last))) = (stops.first(), stops.last()) else {
        return tiles;
    };

    if start == end {
        if extend == Extend::Pad {
            if start > 0.0 {
                emit(&mut tiles, 0.0, first, start, first);
            }
            if end < 360.0 {
                emit(&mut tiles, end, last, 360.0, last);
            }
        }
        return tiles;
    }

    let angles: Vec<f32> =
        stops.iter().map(|&(t, _)| start + t * (end - start)).collect();
    let colors: Vec<Rgba> = stops.iter().map(|&(_, c)| c).collect();
    let n = stops.len();

    if extend == Extend::Pad {
        // Before the first stop, the first color; after the last, the last.
        if angles[0] > 0.0 {
            emit(&mut tiles, 0.0, colors[0], angles[0], colors[0]);
        }
        for i in 1..n {
            emit(&mut tiles, angles[i - 1], colors[i - 1], angles[i], colors[i]);
        }
        if angles[n - 1] < 360.0 {
            emit(&mut tiles, angles[n - 1], colors[n - 1], 360.0, colors[n - 1]);
        }
        return tiles;
    }

    let span = angles[n - 1] - angles[0];
    if span.is_nan() || span < 1e-6 {
        return tiles;
    }
    if span < 360.0 / MAX_SWEEP_TILES as f32 {
        // The pattern repeats faster than the tiles can follow: fill the
        // circle with its average color, with alpha multiplied in.
        let (mut r, mut g, mut b, mut a) = (0.0, 0.0, 0.0, 0.0);
        for i in 1..n {
            let w = (angles[i] - angles[i - 1]) / span * 0.5;
            for c in [colors[i - 1], colors[i]] {
                r += w * f32::from(c.red) * c.alpha;
                g += w * f32::from(c.green) * c.alpha;
                b += w * f32::from(c.blue) * c.alpha;
                a += w * c.alpha;
            }
        }
        let un =
            |x: f32| if a > 0.0 { (x / a).round().clamp(0.0, 255.0) as u8 } else { 0 };
        let average = Rgba { red: un(r), green: un(g), blue: un(b), alpha: a };
        emit(&mut tiles, 0.0, average, 360.0, average);
        return tiles;
    }

    // The first period that can reach 0 degrees, and one more for rounding.
    let first_period = (-angles[0].max(angles[n - 1]) / span).floor() as i64 - 1;
    let mut iterations = 0;
    for l in first_period.. {
        for i in 1..n {
            iterations += 1;
            if iterations > 256 * MAX_SWEEP_TILES || tiles.len() >= MAX_SWEEP_TILES {
                return tiles;
            }
            let shift = l as f32 * span;
            let (a0, a1, c0, c1) = if l % 2 != 0 && extend == Extend::Reflect {
                (
                    angles[0] + angles[n - 1] - angles[n - i] + shift,
                    angles[0] + angles[n - 1] - angles[n - 1 - i] + shift,
                    colors[n - i],
                    colors[n - 1 - i],
                )
            } else {
                (angles[i - 1] + shift, angles[i] + shift, colors[i - 1], colors[i])
            };
            if a0 >= 360.0 {
                return tiles;
            }
            emit(&mut tiles, a0, c0, a1, c1);
        }
    }
    tiles
}

/// A tile of a sweep gradient: from an angle and color to another.
type SweepTile = (f32, Rgba, f32, Rgba);

/// Adds the part of a tile within 0 to 360 degrees.
fn emit(tiles: &mut Vec<SweepTile>, a0: f32, c0: Rgba, a1: f32, c1: Rgba) {
    let (t0, t1) = (a0.max(0.0), a1.min(360.0));
    if t0 > t1 {
        return;
    }
    let at = |t: f32| {
        if a1 > a0 { lerp_premultiplied(c0, c1, (t - a0) / (a1 - a0)) } else { c0 }
    };
    let d0 = if t0 != a0 { at(t0) } else { c0 };
    let d1 = if t1 != a1 { at(t1) } else { c1 };
    tiles.push((t0, d0, t1, d1));
}

/// Interpolates two colors with premultiplied alpha.
fn lerp_premultiplied(c0: Rgba, c1: Rgba, t: f32) -> Rgba {
    let alpha = c0.alpha + (c1.alpha - c0.alpha) * t;
    let channel = |x: u8, y: u8| {
        let p = f32::from(x) * c0.alpha
            + (f32::from(y) * c1.alpha - f32::from(x) * c0.alpha) * t;
        if alpha > 0.0 { (p / alpha).round().clamp(0.0, 255.0) as u8 } else { 0 }
    };
    Rgba {
        red: channel(c0.red, c1.red),
        green: channel(c0.green, c1.green),
        blue: channel(c0.blue, c1.blue),
        alpha,
    }
}

/// Inverts a transform, if it can be.
fn invert(ts: Matrix<f32>) -> Option<Matrix<f32>> {
    let det = ts.xx * ts.yy - ts.yx * ts.xy;
    if det.abs() < f32::EPSILON || !det.is_finite() {
        return None;
    }
    let (xx, yx, xy, yy) = (ts.yy / det, -ts.yx / det, -ts.xy / det, ts.xx / det);
    Some(Matrix {
        xx,
        yx,
        xy,
        yy,
        dx: -(xx * ts.dx + xy * ts.dy),
        dy: -(yx * ts.dx + yy * ts.dy),
    })
}

/// Applies a transform to a point.
fn apply(ts: Matrix<f32>, x: f32, y: f32) -> (f32, f32) {
    (ts.xx * x + ts.xy * y + ts.dx, ts.yx * x + ts.yy * y + ts.dy)
}

/// How `Plus` is written: `plus-lighter`, or `screen` where that isn't
/// supported, as in HarfBuzz.
const PLUS: &str = "screen; mix-blend-mode: plus-lighter";

/// The SVG blend mode for a composite mode, if there is one.
fn blend_mode(mode: CompositeMode) -> Option<&'static str> {
    Some(match mode {
        CompositeMode::SrcOver => "normal",
        CompositeMode::Screen => "screen",
        CompositeMode::Overlay => "overlay",
        CompositeMode::Darken => "darken",
        CompositeMode::Lighten => "lighten",
        CompositeMode::ColorDodge => "color-dodge",
        CompositeMode::ColorBurn => "color-burn",
        CompositeMode::HardLight => "hard-light",
        CompositeMode::SoftLight => "soft-light",
        CompositeMode::Difference => "difference",
        CompositeMode::Exclusion => "exclusion",
        CompositeMode::Multiply => "multiply",
        CompositeMode::HslHue => "hue",
        CompositeMode::HslSaturation => "saturation",
        CompositeMode::HslColor => "color",
        CompositeMode::HslLuminosity => "luminosity",
        _ => return None,
    })
}

fn write_transform_attribute(svg: &mut XmlWriter, name: &str, ts: Matrix<f32>) {
    if ts != Matrix::IDENTITY {
        svg.write_attribute_fmt(
            name,
            format_args!(
                "matrix({} {} {} {} {} {})",
                ts.xx, ts.yx, ts.xy, ts.yy, ts.dx, ts.dy
            ),
        );
    }
}

fn write_spread_method_attribute(svg: &mut XmlWriter, extend: Extend) {
    svg.write_attribute(
        "spreadMethod",
        match extend {
            Extend::Repeat => &"repeat",
            Extend::Reflect => &"reflect",
            _ => &"pad",
        },
    );
}

fn write_color_attribute(svg: &mut XmlWriter, name: &str, color: Rgba) {
    svg.write_attribute_fmt(
        name,
        format_args!("rgb({}, {}, {})", color.red, color.green, color.blue),
    );
}
