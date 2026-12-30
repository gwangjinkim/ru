//! Where a base plot lies on its device: GNU R's nested regions (the device, the inner region
//! the outer margins leave, the figure, the plot and the data window) and the conversions
//! between their units.
//!
//! The regions are state, not a function of the parameters: GNU R lays them out again only
//! when a layout parameter is set and when a figure starts, so a `cex` or `pty` set in between
//! waits for that. Every conversion goes through device units in GNU R's order of operations,
//! since `par()`, `strwidth()` and `grconvertX()` report the numbers.
//!
//! The two axes follow the same rules, so `axis` is 0 across and 1 up. Regions are
//! `[x0, x1, y0, y1]` and margins `[bottom, left, top, right]`, as in `par`.

use {
    crate::engine::DevDesc,
    bincode::{Decode, Encode},
};

/// The units GNU R measures a plot in, apart from the margins' own.
#[derive(Clone, Copy, PartialEq)]
pub enum Unit {
    /// The device's own units, such as pixels or points.
    Device,
    /// Fractions of the device, "ndc".
    Page,
    /// Fractions of the inner region, "nic".
    Inner,
    /// Fractions of the figure region, "nfc".
    Figure,
    /// Fractions of the plot region, "npc".
    Plot,
    /// Data coordinates, "user".
    User,
    Inches,
    /// Lines of margin text, which `mex` stretches.
    Lines,
    /// Lines of text at `par("cex")`.
    Characters,
}

impl Unit {
    /// The unit at position `code` of `graphics:::.units`, apart from the margins.
    pub fn from_code(code: i32) -> Option<Unit> {
        Some(match code {
            1 => Unit::Device,
            2 => Unit::Page,
            7 => Unit::Inner,
            8 => Unit::Figure,
            13 => Unit::User,
            14 => Unit::Inches,
            15 => Unit::Lines,
            16 => Unit::Characters,
            17 => Unit::Plot,
            _ => return None,
        })
    }
}

/// What a set of margins or a region was last given in, from which the others follow.
#[derive(Clone, Copy, PartialEq, Encode, Decode)]
pub enum Source {
    Lines,
    Inches,
    /// Fractions of the enclosing region.
    Fraction,
}

/// One axis of a region in the enclosing region's units: `origin + scale * fraction`.
#[derive(Clone, Copy, Default, Encode, Decode)]
struct Span {
    origin: f64,
    scale: f64,
}

impl Span {
    fn between(low: f64, high: f64) -> Span {
        Span {
            origin: low,
            scale: high - low,
        }
    }

    #[contraction::contract]
    fn outward(self, fraction: f64) -> f64 {
        self.origin + fraction * self.scale
    }

    fn inward(self, position: f64) -> f64 {
        (position - self.origin) / self.scale
    }
}

/// The text sizes a layout is measured in, which take effect when it is laid out.
pub struct TextSizes {
    /// `par("cex")`.
    pub cex: f64,
    /// `par("mex")`.
    pub mex: f64,
}

#[derive(Clone, Encode, Decode)]
pub struct Geometry {
    /// Each region on the device.
    page: [Span; 2],
    inner: [Span; 2],
    figure: [Span; 2],
    /// The data window in the figure region. It stays as the last `plot.window` set it when
    /// the margins or the layout change.
    window: [Span; 2],
    /// One inch, character and margin line as a fraction of the device.
    per_inch: [f64; 2],
    per_character: [f64; 2],
    per_line: [f64; 2],

    pub outer_source: Source,
    pub oma: [f64; 4],
    pub omi: [f64; 4],
    pub omd: [f64; 4],

    /// Whether the layout places the figure; otherwise `fig` or `fin` does.
    pub default_figure: bool,
    pub figure_source: Source,
    pub fig: [f64; 4],
    pub fin: [f64; 2],

    pub margin_source: Source,
    pub mar: [f64; 4],
    pub mai: [f64; 4],

    /// Whether the margins place the plot region; otherwise `plt` or `pin` does.
    pub default_plot: bool,
    pub plot_source: Source,
    pub plt: [f64; 4],
    pub pin: [f64; 2],
    /// `par("pty") == "s"`: the margins leave a square plot region.
    pub square: bool,

    pub layout: Layout,

    /// The data limits, and their decades, which place the window on a log axis.
    pub usr: [f64; 4],
    pub logusr: [f64; 4],
    pub log: [bool; 2],
}

impl Geometry {
    pub fn new(device: &DevDesc, sizes: &TextSizes) -> Geometry {
        let mut geometry = Geometry {
            page: [Span::default(); 2],
            inner: [Span::default(); 2],
            figure: [Span::default(); 2],
            window: [Span::default(); 2],
            per_inch: [0.0; 2],
            per_character: [0.0; 2],
            per_line: [0.0; 2],
            outer_source: Source::Lines,
            oma: [0.0; 4],
            omi: [0.0; 4],
            omd: [0.0; 4],
            default_figure: true,
            figure_source: Source::Fraction,
            fig: [0.0, 1.0, 0.0, 1.0],
            fin: [0.0; 2],
            margin_source: Source::Lines,
            mar: [5.1, 4.1, 4.1, 2.1],
            mai: [0.0; 4],
            default_plot: true,
            plot_source: Source::Fraction,
            plt: [0.0; 4],
            pin: [0.0; 2],
            square: false,
            layout: Layout::grid(1, 1, false),
            usr: [0.0, 1.0, 0.0, 1.0],
            logusr: [0.0; 4],
            log: [false; 2],
        };
        geometry.lay_out(device, sizes);
        geometry
    }

    /// Lays every region out again from the parameters, GNU R's `GReset`.
    pub fn lay_out(&mut self, device: &DevDesc, sizes: &TextSizes) {
        self.measure_page(device, sizes);
        self.place_inner_region();
        self.place_figure();
        self.place_plot();
    }

    #[contraction::contract]
    fn measure_page(&mut self, device: &DevDesc, sizes: &TextSizes) {
        let aspect = device.ipr[1] / device.ipr[0];
        self.page = [
            Span::between(device.left, device.right),
            Span::between(device.bottom, device.top),
        ];
        let [across, up] = self.page.map(|span| span.scale);
        self.per_inch = [
            1.0 / (across * device.ipr[0]).abs(),
            1.0 / (up * device.ipr[1]).abs(),
        ];
        let TextSizes { cex, mex } = *sizes;
        self.per_character = [
            (cex * device.cra[1] * aspect / across).abs(),
            (cex * device.cra[1] / up).abs(),
        ];
        self.per_line = [
            (mex * cex * device.cra[1] * aspect / across).abs(),
            (mex * cex * device.cra[1] / up).abs(),
        ];
    }

    fn place_inner_region(&mut self) {
        let side_axis = |side: usize| usize::from(side % 2 == 0);
        let from_lines = |geometry: &Geometry, unit: Unit| {
            std::array::from_fn(|side| {
                geometry.length(side_axis(side), geometry.oma[side], Unit::Lines, unit)
            })
        };
        match self.outer_source {
            Source::Lines => {
                self.omi = from_lines(self, Unit::Inches);
                self.omd = inside(from_lines(self, Unit::Page));
            }
            Source::Inches => {
                self.oma = std::array::from_fn(|side| {
                    self.length(side_axis(side), self.omi[side], Unit::Inches, Unit::Lines)
                });
                self.omd = inside(std::array::from_fn(|side| {
                    self.length(side_axis(side), self.omi[side], Unit::Inches, Unit::Page)
                }));
            }
            Source::Fraction => {
                let [x0, x1, y0, y1] = self.omd;
                let margins = [y0, x0, 1.0 - y1, 1.0 - x1];
                self.oma = std::array::from_fn(|side| {
                    self.length(side_axis(side), margins[side], Unit::Page, Unit::Lines)
                });
                self.omi = std::array::from_fn(|side| {
                    self.length(side_axis(side), margins[side], Unit::Page, Unit::Inches)
                });
            }
        }
        self.inner = [0, 1].map(|axis| {
            let low = self.position_to_device(axis, self.oma[1 - axis], Unit::Lines);
            let far = self.length(axis, self.oma[3 - axis], Unit::Lines, Unit::Page);
            Span::between(low, self.page[axis].outward(1.0 - far))
        });
    }

    fn place_figure(&mut self) {
        if self.default_figure {
            self.fig = self.layout_region();
            self.figure_source = Source::Fraction;
        }
        if self.figure_source == Source::Inches {
            self.fig = self.centred(self.fin, Unit::Inner);
        } else {
            self.fin = self.extent_in_inches(self.fig, Unit::Inner);
        }
        self.figure = [0, 1].map(|axis| {
            Span::between(
                self.inner[axis].outward(self.fig[2 * axis]),
                self.inner[axis].outward(self.fig[2 * axis + 1]),
            )
        });
    }

    fn place_plot(&mut self) {
        let side_axis = |side: usize| usize::from(side % 2 == 0);
        if self.margin_source == Source::Inches {
            self.mar = std::array::from_fn(|side| {
                self.length(side_axis(side), self.mai[side], Unit::Inches, Unit::Lines)
            });
        } else {
            self.mai = std::array::from_fn(|side| {
                self.length(side_axis(side), self.mar[side], Unit::Lines, Unit::Inches)
            });
        }
        if self.default_plot {
            self.plt = inside(std::array::from_fn(|side| {
                self.length(side_axis(side), self.mar[side], Unit::Lines, Unit::Figure)
            }));
            if self.square {
                self.shrink_to_square();
            }
            self.plot_source = Source::Fraction;
        }
        if self.plot_source == Source::Inches {
            self.plt = self.centred(self.pin, Unit::Figure);
        } else {
            self.pin = self.extent_in_inches(self.plt, Unit::Figure);
        }
    }

    /// Shortens the plot region's longer side to its shorter one, about its centre.
    #[contraction::contract]
    fn shrink_to_square(&mut self) {
        let [width, height] = self.extent_in_inches(self.plt, Unit::Figure);
        let (longer, side) = if width > height {
            (0, height)
        } else {
            (1, width)
        };
        let half = 0.5 * self.length(longer, side, Unit::Inches, Unit::Figure);
        let centre = 0.5 * (self.plt[2 * longer + 1] + self.plt[2 * longer]);
        self.plt[2 * longer] = centre - half;
        self.plt[2 * longer + 1] = centre + half;
    }

    /// The size in inches of `region`, which is in fractions of the region `unit` names.
    fn extent_in_inches(&self, region: [f64; 4], unit: Unit) -> [f64; 2] {
        [0, 1].map(|axis| {
            let extent = region[2 * axis + 1] - region[2 * axis];
            self.length(axis, extent, unit, Unit::Inches)
        })
    }

    /// The region of `size` inches in the middle of the region `unit` names, in its fractions.
    fn centred(&self, size: [f64; 2], unit: Unit) -> [f64; 4] {
        let [across, up] = [0, 1].map(|axis| {
            let extent = self.length(axis, size[axis], Unit::Inches, unit);
            let low = 0.5 - extent / 2.0;
            [low, low + extent]
        });
        [across[0], across[1], up[0], up[1]]
    }

    /// Spreads the data limits over the plot region, GNU R's `GMapWin2Fig`.
    #[contraction::contract]
    pub fn map_window(&mut self) {
        for axis in [0, 1] {
            let [low, high] = [2 * axis, 2 * axis + 1];
            let plot = self.plt[high] - self.plt[low];
            self.window[axis] = if self.log[axis] {
                let scale = plot / (self.logusr[high] - self.logusr[low]);
                Span {
                    origin: self.plt[low] - scale * self.logusr[low],
                    scale,
                }
            } else {
                // Halved, limits at both ends of the double range have a finite difference.
                let scale = plot / (self.usr[high] * 0.5 - self.usr[low] * 0.5) * 0.5;
                Span {
                    origin: self.plt[low] - scale * self.usr[low],
                    scale,
                }
            };
        }
    }

    /// `par("usr")`: the data limits, in decades on a log axis.
    pub fn limits(&self) -> [f64; 4] {
        std::array::from_fn(|end| {
            if self.log[end / 2] {
                self.logusr[end]
            } else {
                self.usr[end]
            }
        })
    }

    /// A length along `axis` converted between units. On a log axis a length in data units is
    /// one in decades.
    pub fn length(&self, axis: usize, value: f64, from: Unit, to: Unit) -> f64 {
        let device = self.length_to_device(axis, value, from);
        self.length_from_device(axis, device, to)
    }

    pub fn length_to_device(&self, axis: usize, value: f64, unit: Unit) -> f64 {
        let page = self.page[axis].scale.abs();
        let figure = self.figure[axis].scale.abs();
        match unit {
            Unit::Device => value,
            Unit::Page => value * page,
            Unit::Inner => value * self.inner[axis].scale.abs(),
            Unit::Figure => value * figure,
            Unit::Plot => value * self.plot_extent(axis) * figure,
            Unit::User => value * self.window[axis].scale * figure,
            Unit::Inches => value * self.per_inch[axis] * page,
            Unit::Lines => value * self.per_line[axis] * page,
            Unit::Characters => value * self.per_character[axis] * page,
        }
    }

    pub fn length_from_device(&self, axis: usize, value: f64, unit: Unit) -> f64 {
        let page = value / self.page[axis].scale.abs();
        let figure = value / self.figure[axis].scale.abs();
        match unit {
            Unit::Device => value,
            Unit::Page => page,
            Unit::Inner => value / self.inner[axis].scale.abs(),
            Unit::Figure => figure,
            Unit::Plot => figure / self.plot_extent(axis),
            Unit::User => figure / self.window[axis].scale,
            Unit::Inches => page / self.per_inch[axis],
            Unit::Lines => page / self.per_line[axis],
            Unit::Characters => page / self.per_character[axis],
        }
    }

    /// A position along `axis` converted between units. Inches, lines and characters count
    /// from the device's edge.
    pub fn position(&self, axis: usize, value: f64, from: Unit, to: Unit) -> f64 {
        let device = self.position_to_device(axis, value, from);
        self.position_from_device(axis, device, to)
    }

    #[contraction::contract]
    pub fn position_to_device(&self, axis: usize, value: f64, unit: Unit) -> f64 {
        let (page, figure) = (self.page[axis], self.figure[axis]);
        match unit {
            Unit::Device => value,
            Unit::Page => page.outward(value),
            Unit::Inner => self.inner[axis].outward(value),
            Unit::Figure => figure.outward(value),
            Unit::Plot => figure.outward(self.plt[2 * axis] + value * self.plot_extent(axis)),
            Unit::User => {
                let value = if self.log[axis] {
                    decades(value)
                } else {
                    value
                };
                figure.outward(self.window[axis].outward(value))
            }
            Unit::Inches => page.outward(value * self.per_inch[axis]),
            Unit::Lines => page.outward(value * self.per_line[axis]),
            Unit::Characters => page.outward(value * self.per_character[axis]),
        }
    }

    pub fn position_from_device(&self, axis: usize, value: f64, unit: Unit) -> f64 {
        let page = self.page[axis].inward(value);
        let figure = self.figure[axis].inward(value);
        match unit {
            Unit::Device => value,
            Unit::Page => page,
            Unit::Inner => self.inner[axis].inward(value),
            Unit::Figure => figure,
            Unit::Plot => (figure - self.plt[2 * axis]) / self.plot_extent(axis),
            Unit::User => {
                let value = self.window[axis].inward(figure);
                if self.log[axis] {
                    10f64.powf(value)
                } else {
                    value
                }
            }
            Unit::Inches => page / self.per_inch[axis],
            Unit::Lines => page / self.per_line[axis],
            Unit::Characters => page / self.per_character[axis],
        }
    }

    /// `axis` from data coordinates to inches, for drawing.
    pub fn user_axis(&self, axis: usize) -> UserAxis {
        UserAxis {
            window: self.window[axis],
            figure: self.figure[axis],
            page: self.page[axis],
            per_inch: self.per_inch[axis],
            log: self.log[axis],
        }
    }

    fn plot_extent(&self, axis: usize) -> f64 {
        self.plt[2 * axis + 1] - self.plt[2 * axis]
    }

    /// The current figure's place in the inner region, GNU R's `mapFigureRegion`.
    fn layout_region(&self) -> [f64; 4] {
        let layout = &self.layout;
        if !layout.complex {
            let [row, column] = layout.current_cell();
            let (rows, columns) = (layout.rows as f64, layout.columns as f64);
            return [
                column as f64 / columns,
                (column + 1) as f64 / columns,
                (layout.rows - row - 1) as f64 / rows,
                (layout.rows - row) as f64 / rows,
            ];
        }
        let centimetres =
            [0, 1].map(|axis| self.length(axis, 1.0, Unit::Inner, Unit::Inches) * 2.54);
        let [widths, heights] = layout.track_fractions(centimetres);
        let Some([rows, columns]) = layout.extent_of_current() else {
            return [0.0, 1.0, 0.0, 1.0];
        };
        let total = |tracks: &[f64]| tracks.iter().fold(0.0, |sum, track| sum + track);
        let (width, height) = (total(&widths), total(&heights));
        [
            (0.5 - width / 2.0) + total(&widths[..columns[0]]),
            (0.5 - width / 2.0) + total(&widths[..=columns[1]]),
            (0.5 - height / 2.0) + height - total(&heights[..=rows[1]]),
            (0.5 - height / 2.0) + height - total(&heights[..rows[0]]),
        ]
    }

    /// Why the regions cannot hold a plot, if they cannot, in GNU R's words.
    pub fn failure(&self) -> Option<&'static str> {
        let ordered = |region: [f64; 4]| region[0] < region[1] && region[2] < region[3];
        // The tolerance is the single precision epsilon, as in GNU R.
        let slack = f64::from(f32::EPSILON);
        let fits = |[x0, x1, y0, y1]: [f64; 4]| {
            x0 > -slack && x1 < 1.0 + slack && y0 > -slack && y1 < 1.0 + slack
        };
        if !ordered(self.fig) {
            Some("outer margins too large (figure region too small)")
        } else if !fits(self.fig) {
            Some("figure region too large")
        } else if !ordered(self.plt) {
            Some("figure margins too large")
        } else if !fits(self.plt) {
            Some("plot region too large")
        } else {
            None
        }
    }
}

/// Data coordinates to device inches on one axis, which is linear in the coordinate, or in
/// its logarithm on a log axis.
#[derive(Clone, Copy)]
pub struct UserAxis {
    window: Span,
    figure: Span,
    page: Span,
    per_inch: f64,
    log: bool,
}

impl UserAxis {
    pub fn inches(self, value: f64) -> f64 {
        self.unlogged_inches(if self.log { decades(value) } else { value })
    }

    /// Like [`UserAxis::inches`], for a coordinate already in decades on a log axis.
    pub fn unlogged_inches(self, value: f64) -> f64 {
        let device = self.figure.outward(self.window.outward(value));
        self.page.inward(device) / self.per_inch
    }

    pub fn user(self, inches: f64) -> f64 {
        let device = self.page.outward(inches * self.per_inch);
        let value = self.window.inward(self.figure.inward(device));
        if self.log { 10f64.powf(value) } else { value }
    }

    /// The inches a data unit spans, or a decade on a log axis, negative when it runs
    /// backwards.
    pub fn scale(self) -> f64 {
        self.window.scale * self.figure.scale / self.page.scale / self.per_inch
    }
}

/// The region that margins given in its enclosing region's fractions leave.
fn inside([bottom, left, top, right]: [f64; 4]) -> [f64; 4] {
    [left, 1.0 - right, bottom, 1.0 - top]
}

/// GNU R's `R_Log10`, which gives numbers without a logarithm none.
pub fn decades(value: f64) -> f64 {
    if value.is_finite() && value > 0.0 {
        value.log10()
    } else {
        interp::values::na_real()
    }
}

/// An array of figures from `mfrow`, `mfcol` or `layout`. `cells` holds the figure number of
/// each cell, row by row.
#[derive(Clone, Encode, Decode)]
pub struct Layout {
    pub rows: usize,
    pub columns: usize,
    pub cells: Vec<usize>,
    pub figures: usize,
    pub widths: Vec<f64>,
    pub heights: Vec<f64>,
    pub cm_widths: Vec<bool>,
    pub cm_heights: Vec<bool>,
    pub respect: Respect,
    /// The figure being drawn, from 1; the last one before the first plot, so that the
    /// next `plot.new` starts a page.
    pub current: usize,
    /// Whether `layout` made it, rather than `mfrow` or `mfcol`.
    pub complex: bool,
    /// Whether figures run down the columns, as `mfcol` asks.
    pub by_column: bool,
}

/// Which cells of a layout keep one scale in both directions.
#[derive(Clone, Encode, Decode)]
pub enum Respect {
    Nothing,
    Everything,
    /// The marked cells, row by row.
    Cells(Vec<bool>),
}

impl Layout {
    pub fn grid(rows: usize, columns: usize, by_column: bool) -> Self {
        let cells = (0..rows * columns)
            .map(|cell| {
                let (row, column) = (cell / columns, cell % columns);
                if by_column {
                    column * rows + row + 1
                } else {
                    cell + 1
                }
            })
            .collect();
        Layout {
            rows,
            columns,
            cells,
            figures: rows * columns,
            widths: vec![1.0; columns],
            heights: vec![1.0; rows],
            cm_widths: vec![false; columns],
            cm_heights: vec![false; rows],
            respect: Respect::Nothing,
            current: rows * columns,
            complex: false,
            by_column,
        }
    }

    /// The text size reduction GNU R applies to an array of figures.
    pub fn cex(&self) -> f64 {
        if self.rows > 2 || self.columns > 2 {
            0.66
        } else if self.rows == 2 && self.columns == 2 {
            0.83
        } else {
            1.0
        }
    }

    /// The row and column of the current figure's top-left cell, from 0.
    pub fn current_cell(&self) -> [usize; 2] {
        if self.complex {
            return self
                .extent_of_current()
                .map_or([0, 0], |[rows, columns]| [rows[0], columns[0]]);
        }
        let index = self.current.saturating_sub(1);
        if self.by_column {
            [index % self.rows, index / self.rows]
        } else {
            [index / self.columns, index % self.columns]
        }
    }

    /// The first and last row and column that the current figure covers.
    fn extent_of_current(&self) -> Option<[[usize; 2]; 2]> {
        let mut extent: Option<[[usize; 2]; 2]> = None;
        for (cell, figure) in self.cells.iter().enumerate() {
            if *figure == self.current {
                let place = [cell / self.columns, cell % self.columns];
                let known = extent.get_or_insert(place.map(|index| [index, index]));
                for (range, index) in known.iter_mut().zip(place) {
                    *range = [range[0].min(index), range[1].max(index)];
                }
            }
        }
        extent
    }

    /// The widths and heights as fractions of an inner region of `size` centimetres, GNU R's
    /// `layoutRegions`.
    fn track_fractions(&self, size: [f64; 2]) -> [Vec<f64>; 2] {
        let cm = [&self.cm_widths, &self.cm_heights];
        let mut tracks = [self.widths.clone(), self.heights.clone()];
        let every = [0, 1].map(|axis| cm[axis].iter().all(|cm| *cm));
        let none = [0, 1].map(|axis| cm[axis].iter().all(|cm| !*cm));
        if every == [true, true] {
            for axis in [0, 1] {
                divide(&mut tracks[axis], cm[axis], true, size[axis]);
            }
        } else if none == [true, true] {
            self.share(&mut tracks, size);
        } else if every[0] || every[1] {
            // One axis is all centimetres; the other mixes them with shares of the rest.
            let fixed = usize::from(!every[0]);
            let mixed = 1 - fixed;
            divide(&mut tracks[fixed], cm[fixed], true, size[fixed]);
            let [shares, centimetres] =
                [false, true].map(|which| sum_of(&tracks[mixed], cm[mixed], which));
            divide(&mut tracks[mixed], cm[mixed], false, shares);
            let rest = (size[mixed] - centimetres) / size[mixed];
            scale(&mut tracks[mixed], cm[mixed], rest);
            divide(&mut tracks[mixed], cm[mixed], true, size[mixed]);
        } else {
            let rest = [0, 1].map(|axis| size[axis] - sum_of(&tracks[axis], cm[axis], true));
            self.share(&mut tracks, rest);
            for axis in [0, 1] {
                divide(&mut tracks[axis], cm[axis], true, size[axis]);
            }
            for axis in [0, 1] {
                scale(&mut tracks[axis], cm[axis], rest[axis] / size[axis]);
            }
        }
        tracks
    }

    /// Turns the relative tracks into fractions of the `size` centimetres they share.
    #[contraction::contract]
    fn share(&self, tracks: &mut [Vec<f64>; 2], size: [f64; 2]) {
        let cm = [&self.cm_widths, &self.cm_heights];
        let shares =
            |tracks: &[Vec<f64>; 2]| [0, 1].map(|axis| sum_of(&tracks[axis], cm[axis], false));
        if let Respect::Cells(respected) = &self.respect {
            // The axis with room to spare stretches the tracks without a respected cell.
            let [width, height] = shares(tracks);
            let loose = usize::from(size[1] / height > size[0] / width);
            let other = 1 - loose;
            let kept: Vec<bool> = (0..tracks[loose].len())
                .map(|track| {
                    !cm[loose][track]
                        && respected.iter().enumerate().any(|(cell, respected)| {
                            let place = [cell % self.columns, cell / self.columns];
                            *respected && place[loose] == track
                        })
                })
                .collect();
            let stretched = tracks[loose]
                .iter()
                .zip(&kept)
                .filter(|(_, kept)| !**kept)
                .fold(0.0, |sum, (track, _)| sum + track);
            let totals = [width, height];
            let room = totals[other] * size[loose] / size[other] - totals[loose] + stretched;
            for (track, kept) in tracks[loose].iter_mut().zip(&kept) {
                if !kept {
                    *track = room * *track / stretched;
                }
            }
        }
        let [width, height] = shares(tracks);
        for (axis, total) in [width, height].into_iter().enumerate() {
            divide(&mut tracks[axis], cm[axis], false, total);
        }
        if !matches!(self.respect, Respect::Nothing) {
            let layout_aspect = height / width;
            let inner_aspect = size[1] / size[0];
            let fill = if layout_aspect < inner_aspect {
                [1.0, layout_aspect / inner_aspect]
            } else {
                [inner_aspect / layout_aspect, 1.0]
            };
            for axis in [0, 1] {
                scale(&mut tracks[axis], cm[axis], fill[axis]);
            }
        }
    }
}

/// The sum of the tracks that are in centimetres, or of those that are not.
fn sum_of(tracks: &[f64], cm: &[bool], in_centimetres: bool) -> f64 {
    tracks
        .iter()
        .zip(cm)
        .filter(|(_, cm)| **cm == in_centimetres)
        .fold(0.0, |sum, (track, _)| sum + track)
}

fn divide(tracks: &mut [f64], cm: &[bool], in_centimetres: bool, total: f64) {
    for (track, cm) in tracks.iter_mut().zip(cm) {
        if *cm == in_centimetres {
            *track /= total;
        }
    }
}

/// Scales the tracks that are not in centimetres.
fn scale(tracks: &mut [f64], cm: &[bool], factor: f64) {
    for (track, cm) in tracks.iter_mut().zip(cm) {
        if !cm {
            *track *= factor;
        }
    }
}
