//! The fonts of the PDF and PostScript devices: families from R's `pdfFonts()` and
//! `postscriptFonts()` databases, the Adobe font metrics (AFM) files and encoding files they
//! name, and lines of text set in them. It follows GNU R's `devPS.c`, whose reading of those
//! files decides how wide a string is and so where labels go.

use {
    interp::{
        eval,
        platform::Iconv,
        unwind::{R, error},
        values::{self, length},
    },
    std::{
        cell::RefCell,
        io::Read,
        path::{Path, PathBuf},
        rc::Rc,
    },
};

/// The metrics of one character in thousandths of the font size.
#[derive(Clone, Copy)]
struct Character {
    width: i16,
    /// How far the character reaches below the baseline, as a coordinate.
    bottom: i16,
    top: i16,
}

/// How much closer or further apart the character `right` stands after `left`.
struct KerningPair {
    left: u8,
    right: u8,
    adjustment: i16,
}

/// The metrics of one font from its AFM file, its characters numbered by an encoding.
pub struct FontMetrics {
    pub name: String,
    pub bounding_box: [i16; 4],
    pub cap_height: Option<i16>,
    pub x_height: Option<i16>,
    pub ascender: Option<i16>,
    pub descender: Option<i16>,
    pub stem_width: Option<i16>,
    pub italic_angle: i16,
    pub fixed_pitch: bool,
    characters: [Option<Character>; 256],
    kerning: Vec<KerningPair>,
    /// Where in `kerning` the pairs of each left character start, and the last of them.
    /// GNU R searches up to the last pair but leaves that one out.
    kerning_range: [(usize, usize); 256],
}

/// A character's or string's width and its extent above and below the baseline, as multiples
/// of the font size.
#[derive(Clone, Copy, Default)]
pub struct Extent {
    pub ascent: f64,
    pub descent: f64,
    pub width: f64,
}

/// The names an encoding file gives its 256 characters, and the character set text is
/// converted to for it.
pub struct FontEncoding {
    path: String,
    pub name: String,
    pub character_set: String,
    pub glyphs: Vec<String>,
}

/// A Type 1 font family: the plain, bold, italic, bold italic and symbol faces.
pub struct FontFamily {
    pub encoding: Rc<FontEncoding>,
    pub faces: [FontMetrics; 5],
}

/// What a family name stands for on a device.
#[derive(Clone)]
pub enum Font {
    Type1(Rc<FontFamily>),
    /// A CID-keyed family for East Asian text, which has metrics for its symbol face only.
    CidKeyed(Rc<FontMetrics>),
}

/// One line of text set in a family's face: the characters in the family's encoding.
#[derive(Clone)]
pub struct SetText {
    pub family: Rc<FontFamily>,
    pub face: usize,
    pub bytes: Vec<u8>,
    /// The extra space after each character, in thousandths of the font size.
    pub adjustments: Vec<i16>,
}

/// The fonts of an open PDF or PostScript device.
pub struct DeviceFonts {
    database: Database,
    encoding: Rc<FontEncoding>,
    default: Font,
    loaded: RefCell<Vec<(String, Font)>>,
    kerning: bool,
}

/// R's font databases.
#[derive(Clone, Copy, PartialEq)]
pub enum Database {
    Pdf,
    Postscript,
}

/// The families and encodings loaded in this session, which later devices share.
#[derive(Default)]
struct Loaded {
    encodings: Vec<(Database, Rc<FontEncoding>)>,
    fonts: Vec<(Database, String, Font)>,
}

thread_local! {
    static LOADED: RefCell<Loaded> = RefCell::default();
}

/// Whether a family was loaded in this session, as `Type1FontInUse` and `CIDFontInUse` ask.
pub fn in_use(name: &str, database: Database, cid_keyed: bool) -> bool {
    LOADED.with_borrow(|loaded| {
        loaded.fonts.iter().any(|(of, family, font)| {
            *of == database && family == name && matches!(font, Font::CidKeyed(_)) == cid_keyed
        })
    })
}

impl DeviceFonts {
    /// The fonts a device starts with: the family named `family`, or the one the five AFM files
    /// of `family` make up, and the families of `others`.
    pub unsafe fn open(
        database: Database,
        family: &[String],
        encoding: &str,
        others: &[String],
        kerning: bool,
    ) -> R<DeviceFonts> {
        let Some(encoding) = load_encoding(encoding, database)? else {
            return Err(error("failed to load default encoding"));
        };
        let failure = || {
            error(match database {
                Database::Pdf => "failed to initialise default PDF font",
                Database::Postscript => "failed to initialise default PostScript font",
            })
        };
        let default = match family {
            [name] => match database.load(name, &encoding)? {
                Some(font) => font,
                None if database.entry(name)?.is_none() => return Err(error("invalid font type")),
                None => return Err(failure()),
            },
            files => match load_family(files, encoding.clone())? {
                Some(family) => Font::Type1(Rc::new(family)),
                None => return Err(failure()),
            },
        };
        let fonts = DeviceFonts {
            database,
            encoding,
            loaded: RefCell::new(match family {
                [name] => vec![(name.clone(), default.clone())],
                _ => Vec::new(),
            }),
            default,
            kerning,
        };
        for name in others {
            if fonts.database.entry(name)?.is_none() {
                return Err(error("invalid font type"));
            }
            if fonts.add(name)?.is_none() {
                return Err(error(match database {
                    Database::Pdf => "failed to initialise additional PDF fonts",
                    Database::Postscript => "failed to initialise additional PostScript fonts",
                }));
            }
        }
        Ok(fonts)
    }

    /// The font a family name stands for: the device's own for `""`, `None` for a name the
    /// database lacks.
    unsafe fn find(&self, name: &str) -> R<Option<Font>> {
        if name.is_empty() {
            return Ok(Some(self.default.clone()));
        }
        let loaded = self
            .loaded
            .borrow()
            .iter()
            .find(|(known, _)| known == name)
            .cloned();
        if let Some((_, font)) = loaded {
            return Ok(Some(font));
        }
        let Some(entry) = self.database.entry(name)? else {
            warn(&format!(
                "font family '{name}' not found in PostScript font database"
            ))?;
            return Ok(None);
        };
        // A PostScript file names its fonts at the start, before any is used.
        if self.database == Database::Postscript {
            if entry.cid_keyed {
                return Ok(None);
            }
            return Err(error(format!(
                "family '{name}' not included in postscript() device"
            )));
        }
        self.add(name)?
            .map_or_else(|| Err(self.missing()), |font| Ok(Some(font)))
    }

    /// Loads a family of the database for this device.
    unsafe fn add(&self, name: &str) -> R<Option<Font>> {
        let font = self.database.load(name, &self.encoding)?;
        if let Some(font) = &font {
            self.loaded
                .borrow_mut()
                .push((name.to_owned(), font.clone()));
        }
        Ok(font)
    }

    fn missing(&self) -> interp::unwind::Unwind {
        error(match self.database {
            Database::Pdf => "failed to find or load PDF font",
            Database::Postscript => "failed to find or load PostScript font",
        })
    }

    /// The width of `text`, in Adobe's symbol codes for the symbol face and UTF-8 otherwise.
    pub unsafe fn width(&self, text: &[u8], family: &str, face: i32) -> R<f64> {
        let face = face_index(face);
        match self.find(family)? {
            Some(Font::Type1(family)) => {
                let bytes = family.encoded(text, face, false)?;
                let character_set = &family.encoding.character_set;
                family.faces[face].width(&bytes, character_set, self.kerning)
            }
            Some(Font::CidKeyed(symbols)) if face == SYMBOL => symbols.width(text, "", false),
            None if face == SYMBOL => Err(self.missing()),
            _ => {
                let text = String::from_utf8_lossy(text);
                let columns: i32 = text.chars().map(|character| 500 * columns(character)).sum();
                Ok(0.001 * f64::from(columns))
            }
        }
    }

    /// The metrics of one character: 0 stands for the whole font, a negative code for that
    /// Unicode character, and the symbol face takes Adobe's symbol codes.
    pub unsafe fn extent(&self, code: i32, family: &str, face: i32) -> R<Extent> {
        let face = face_index(face);
        match self.find(family)? {
            Some(Font::Type1(family)) => family.extent(code, face),
            Some(Font::CidKeyed(symbols)) if face == SYMBOL => symbols.extent_of(code, ""),
            None if face == SYMBOL => Err(self.missing()),
            _ => {
                let character = char::from_u32(code.unsigned_abs());
                Ok(Extent {
                    ascent: 0.880,
                    descent: 0.120,
                    width: match character {
                        Some('\u{1}'..='\u{ffff}') => 0.5 * f64::from(character.map_or(0, columns)),
                        _ => 1.0,
                    },
                })
            }
        }
    }

    /// `text` ready to be written in its font, or `None` when the family has no font of ours.
    pub unsafe fn set(&self, text: &[u8], family: &str, face: i32) -> R<Option<SetText>> {
        let face = face_index(face);
        let Some(Font::Type1(family)) = self.find(family)? else {
            return Ok(None);
        };
        let bytes = family.encoded(text, face, true)?;
        // Symbols are written without kerning, although their width counts it.
        let metrics = &family.faces[face];
        let adjustments = if self.kerning && face != SYMBOL {
            (0..bytes.len())
                .map(|index| match bytes.get(index + 1) {
                    Some(&right) => metrics.adjustment(bytes[index], right),
                    None => 0,
                })
                .collect()
        } else {
            Vec::new()
        };
        Ok(Some(SetText {
            family,
            face,
            bytes,
            adjustments,
        }))
    }
}

/// The index of the symbol face among a family's faces.
pub const SYMBOL: usize = 4;

/// A context's face number as an index into a family's faces.
fn face_index(face: i32) -> usize {
    match face {
        1..=5 => face as usize - 1,
        _ => 0,
    }
}

fn columns(character: char) -> i32 {
    interp::format::char_width(character) as i32
}

impl SetText {
    /// The width of the line as a multiple of the font size.
    pub fn width(&self) -> f64 {
        let metrics = &self.family.faces[self.face];
        let total: i32 = self
            .bytes
            .iter()
            .map(|&byte| i32::from(metrics.character_width(byte)))
            .chain(self.adjustments.iter().map(|&extra| i32::from(extra)))
            .sum();
        0.001 * f64::from(total)
    }
}

impl FontFamily {
    /// `text` in the family's encoding. ASCII text and symbols are already.
    unsafe fn encoded(&self, text: &[u8], face: usize, substitutions_warn: bool) -> R<Vec<u8>> {
        if face == SYMBOL || text.is_ascii() {
            return Ok(text.to_vec());
        }
        to_character_set(text, &self.encoding.character_set, substitutions_warn)
    }

    unsafe fn extent(&self, code: i32, face: usize) -> R<Extent> {
        let metrics = &self.faces[face];
        let unicode = code.unsigned_abs();
        if face == SYMBOL || unicode < 128 {
            return metrics.extent_of(code, &self.encoding.character_set);
        }
        let Some(character) = char::from_u32(unicode).filter(|_| unicode < 65536) else {
            warn(&format!(
                "font metrics unknown for Unicode character U+{unicode:04X}"
            ))?;
            return Ok(Extent::default());
        };
        let mut utf8 = [0; 4];
        let bytes = to_character_set(
            character.encode_utf8(&mut utf8).as_bytes(),
            &self.encoding.character_set,
            false,
        )?;
        let mut width = 0;
        let mut top = None;
        let mut bottom = None;
        for (index, &byte) in bytes.iter().enumerate() {
            let Some(found) = metrics.characters[usize::from(byte)] else {
                metrics.warn_unknown("metrics", byte, &self.encoding.character_set)?;
                continue;
            };
            width += i32::from(found.width);
            top = top.max(Some(found.top));
            bottom = Some(bottom.map_or(found.bottom, |bottom: i16| bottom.min(found.bottom)));
            if let Some(&right) = bytes.get(index + 1) {
                width += i32::from(metrics.adjustment(byte, right));
            }
        }
        Ok(Extent {
            ascent: 0.001 * f64::from(top.unwrap_or(0)),
            descent: 0.001 * f64::from(-i32::from(bottom.unwrap_or(0))),
            width: 0.001 * f64::from(width),
        })
    }
}

impl FontMetrics {
    /// The width of a character in thousandths of the font size, 0 when the font lacks it.
    pub fn character_width(&self, code: u8) -> i16 {
        self.characters[usize::from(code)].map_or(0, |character| character.width)
    }

    unsafe fn width(&self, bytes: &[u8], character_set: &str, kerning: bool) -> R<f64> {
        let mut total = 0;
        for (index, &byte) in bytes.iter().enumerate() {
            if self.characters[usize::from(byte)].is_none() {
                self.warn_unknown("width", byte, character_set)?;
            }
            total += i32::from(self.character_width(byte));
            if kerning && let Some(&right) = bytes.get(index + 1) {
                total += i32::from(self.adjustment(byte, right));
            }
        }
        Ok(0.001 * f64::from(total))
    }

    fn adjustment(&self, left: u8, right: u8) -> i16 {
        let (start, last) = self.kerning_range[usize::from(left)];
        self.kerning
            .get(start..last)
            .unwrap_or_default()
            .iter()
            .find(|pair| pair.left == left && pair.right == right)
            .map_or(0, |pair| pair.adjustment)
    }

    /// The metrics of a character by its code in the font, or of the whole font for 0.
    unsafe fn extent_of(&self, code: i32, character_set: &str) -> R<Extent> {
        if code == 0 {
            let [left, bottom, right, top] = self.bounding_box.map(i32::from);
            return Ok(Extent {
                ascent: 0.001 * f64::from(top),
                descent: -0.001 * f64::from(bottom),
                width: 0.001 * f64::from(right - left),
            });
        }
        let code = u8::try_from(code.unsigned_abs()).unwrap_or(0);
        let Some(character) = self.characters[usize::from(code)] else {
            self.warn_unknown("metrics", code, character_set)?;
            return Ok(Extent::default());
        };
        Ok(Extent {
            ascent: 0.001 * f64::from(character.top),
            descent: -0.001 * f64::from(character.bottom),
            width: 0.001 * f64::from(character.width),
        })
    }

    unsafe fn warn_unknown(&self, what: &str, code: u8, character_set: &str) -> R<()> {
        warn(&format!(
            "font {what} unknown for character 0x{code:02x} in encoding {character_set}"
        ))
    }

    /// Reads an AFM file. With an encoding the characters take the places of their names in
    /// it, without one their codes in the file. `None` is a file GNU R gives up on.
    fn parse(text: &str, encoding: Option<&FontEncoding>) -> Option<FontMetrics> {
        let mut metrics = FontMetrics {
            name: String::new(),
            bounding_box: [0; 4],
            cap_height: None,
            x_height: None,
            ascender: None,
            descender: None,
            stem_width: None,
            italic_angle: 0,
            fixed_pitch: false,
            characters: [None; 256],
            kerning: Vec::new(),
            kerning_range: [(0, 0); 256],
        };
        let mut names = vec![String::new(); 256];
        for line in text.lines() {
            let mut words = line.split_ascii_whitespace();
            let number = |word: Option<&str>| word.and_then(|word| word.parse::<i16>().ok());
            match words.next().unwrap_or_default() {
                "FontName" => metrics.name = line["FontName".len()..].trim().to_owned(),
                "FontBBox" => {
                    for side in &mut metrics.bounding_box {
                        *side = number(words.next())?;
                    }
                }
                "CapHeight" => metrics.cap_height = number(words.next()),
                "XHeight" => metrics.x_height = number(words.next()),
                "Ascender" => metrics.ascender = number(words.next()),
                "Descender" => metrics.descender = number(words.next()),
                "StdVW" => metrics.stem_width = number(words.next()),
                // Only the whole degrees count.
                "ItalicAngle" => {
                    metrics.italic_angle = number(words.next()?.split('.').next()).unwrap_or(0);
                }
                "IsFixedPitch" => metrics.fixed_pitch = words.next() == Some("true"),
                "C" => metrics.add_character(line, encoding, &mut names)?,
                "KPX" => {
                    let (left, right) = (words.next()?, words.next()?);
                    let adjustment = number(words.next())?;
                    let place = |name: &str| names.iter().position(|known| known == name);
                    if left != "space"
                        && right != "space"
                        && let (Some(left), Some(right)) = (place(left), place(right))
                    {
                        metrics.kerning.push(KerningPair {
                            left: left as u8,
                            right: right as u8,
                            adjustment,
                        });
                    }
                }
                _ => {}
            }
        }
        for code in 0..256 {
            let of_code = |pair: &KerningPair| usize::from(pair.left) == code;
            if let Some(start) = metrics.kerning.iter().position(of_code) {
                let last = metrics.kerning.iter().rposition(of_code).unwrap_or(start);
                metrics.kerning_range[code] = (start, last);
            }
        }
        Some(metrics)
    }

    /// Reads a line such as `C 65 ; WX 667 ; N A ; B 14 0 654 718 ;`.
    fn add_character(
        &mut self,
        line: &str,
        encoding: Option<&FontEncoding>,
        names: &mut [String],
    ) -> Option<()> {
        let mut fields = line.split(';').map(str::trim);
        let code: i32 = fields.next()?.strip_prefix('C')?.trim().parse().ok()?;
        let width = fields.next()?.strip_prefix("WX")?.trim().parse().ok()?;
        let name = fields.next()?.strip_prefix('N')?.trim();
        let mut sides = fields
            .next()?
            .strip_prefix('B')?
            .split_ascii_whitespace()
            .map(|side| side.parse::<i16>().unwrap_or(0));
        let (_, bottom, _, top) = (sides.next()?, sides.next()?, sides.next()?, sides.next()?);
        let character = Character { width, bottom, top };
        // A few characters stand twice in an encoding; the first and the last place count.
        let places = match encoding {
            Some(encoding) => {
                let mut found = (0..256).filter(|&place| encoding.glyphs[place] == name);
                let first = found.next();
                [first, found.next_back()]
            }
            None => [usize::try_from(code).ok().filter(|&code| code < 256), None],
        };
        for place in places.into_iter().flatten() {
            self.characters[place] = Some(character);
        }
        for (place, slot) in names.iter_mut().enumerate() {
            let named = match encoding {
                Some(encoding) => encoding.glyphs[place] == name,
                None => places[0] == Some(place),
            };
            if named {
                *slot = name.to_owned();
            }
        }
        Some(())
    }
}

/// What R's font database says of a family.
struct Entry {
    cid_keyed: bool,
    metrics: Vec<String>,
    encoding: String,
}

impl Database {
    unsafe fn entry(self, name: &str) -> R<Option<Entry>> {
        let (environment, _) = interp::envir::namespace_binding(
            values::install("grDevices")?,
            values::install(".PSenv")?,
            false,
        )?;
        let variable = match self {
            Database::Pdf => ".PDF.Fonts",
            Database::Postscript => ".PostScript.Fonts",
        };
        let families = eval::find_var(values::install(variable)?, environment)?;
        let names = values::strings(values::names(families));
        let Some(place) = names
            .iter()
            .position(|known| known.as_deref() == Some(name))
        else {
            return Ok(None);
        };
        let family = families.element(place);
        let class = values::get_attr(family, values::install("class")?);
        let cid_keyed = match values::first_string(class).as_deref() {
            Some("Type1Font") => false,
            Some("CIDFont") => true,
            _ => return Ok(None),
        };
        if length(family) < 3 {
            return Ok(None);
        }
        Ok(Some(Entry {
            cid_keyed,
            metrics: values::strings(family.element(1))
                .into_iter()
                .flatten()
                .collect(),
            encoding: values::first_string(family.element(2))
                .map_or_else(String::new, |encoding| encoding.into_owned()),
        }))
    }

    /// Loads a family of the database, or finds it loaded, for a device whose own encoding is
    /// `device_encoding`. `None` is a family the database lacks or whose files cannot be read.
    unsafe fn load(self, name: &str, device_encoding: &Rc<FontEncoding>) -> R<Option<Font>> {
        let Some(entry) = self.entry(name)? else {
            return Ok(None);
        };
        // A family that leaves its encoding to the device can be loaded in several.
        let loaded = LOADED.with_borrow(|loaded| {
            loaded
                .fonts
                .iter()
                .find(|(database, family, font)| {
                    *database == self
                        && family == name
                        && match font {
                            Font::Type1(family) => {
                                entry.encoding != "default"
                                    || family.encoding.character_set
                                        == device_encoding.character_set
                            }
                            Font::CidKeyed(_) => true,
                        }
                })
                .map(|(_, _, font)| font.clone())
        });
        if loaded.is_some() {
            return Ok(loaded);
        }
        let font = if entry.cid_keyed {
            match entry.metrics.last() {
                Some(file) => {
                    load_metrics(file, None)?.map(|symbols| Font::CidKeyed(Rc::new(symbols)))
                }
                None => None,
            }
        } else {
            let encoding = if entry.encoding == "default" {
                Some(device_encoding.clone())
            } else {
                load_encoding(&entry.encoding, self)?
            };
            match encoding {
                Some(encoding) => load_family(&entry.metrics, encoding)?
                    .map(|family| Font::Type1(Rc::new(family))),
                None => None,
            }
        };
        if let Some(font) = &font {
            LOADED.with_borrow_mut(|loaded| {
                loaded.fonts.push((self, name.to_owned(), font.clone()));
            });
        }
        Ok(font)
    }
}

unsafe fn load_family(files: &[String], encoding: Rc<FontEncoding>) -> R<Option<FontFamily>> {
    let mut faces = Vec::with_capacity(5);
    for (face, file) in files.iter().take(5).enumerate() {
        let encoding = (face != SYMBOL).then_some(&*encoding);
        let Some(metrics) = load_metrics(file, encoding)? else {
            return Ok(None);
        };
        faces.push(metrics);
    }
    Ok(faces
        .try_into()
        .ok()
        .map(|faces| FontFamily { encoding, faces }))
}

/// Reads an AFM file, compressed or not, from the path given or from grDevices' own.
unsafe fn load_metrics(file: &str, encoding: Option<&FontEncoding>) -> R<Option<FontMetrics>> {
    let plain = installed("afm", file);
    let compressed = PathBuf::from(format!("{}.gz", plain.display()));
    let contents = if file.contains('/') {
        std::fs::read(&plain)
    } else {
        std::fs::read(compressed).or_else(|_| std::fs::read(&plain))
    };
    let Ok(contents) = contents else {
        warn(&format!(
            "afm file '{}' could not be opened",
            plain.display()
        ))?;
        warn(&format!("cannot load afm file '{file}'"))?;
        return Ok(None);
    };
    let mut decoded = Vec::new();
    let text = if contents.starts_with(&[0x1f, 0x8b]) {
        flate2::read::MultiGzDecoder::new(contents.as_slice())
            .read_to_end(&mut decoded)
            .map(|_| decoded)
    } else {
        Ok(contents)
    };
    let metrics = text
        .ok()
        .and_then(|text| FontMetrics::parse(&String::from_utf8_lossy(&text), encoding));
    if metrics.is_none() {
        warn(&format!("cannot load afm file '{file}'"))?;
    }
    Ok(metrics)
}

/// The encoding a file name or path stands for, or `None` after a warning when there is no such
/// file.
unsafe fn load_encoding(path: &str, database: Database) -> R<Option<Rc<FontEncoding>>> {
    let loaded = LOADED.with_borrow(|loaded| {
        loaded
            .encodings
            .iter()
            .find(|(of, encoding)| *of == database && encoding.path == path)
            .map(|(_, encoding)| encoding.clone())
    });
    if loaded.is_some() {
        return Ok(loaded);
    }
    let file = installed("enc", path);
    let encoding = std::fs::read(&file)
        .or_else(|_| std::fs::read(format!("{}.enc", file.display())))
        .ok()
        .and_then(|contents| FontEncoding::parse(&String::from_utf8_lossy(&contents), path))
        .map(Rc::new);
    match &encoding {
        Some(encoding) => {
            LOADED.with_borrow_mut(|loaded| loaded.encodings.push((database, encoding.clone())));
        }
        None => warn(&format!("failed to load encoding file '{path}'"))?,
    }
    Ok(encoding)
}

impl FontEncoding {
    /// Reads an encoding file: its name, `[`, 256 glyph names and `]`, with comments after `%`
    /// at the start of a word.
    fn parse(text: &str, path: &str) -> Option<FontEncoding> {
        let mut words = text.lines().flat_map(|line| {
            line.split_ascii_whitespace()
                .take_while(|word| !word.starts_with('%'))
        });
        let name = words.next()?.get(1..)?.to_owned();
        words.next()?;
        let mut glyphs = Vec::with_capacity(256);
        for code in 0..256 {
            let word = words.next()?;
            // A hyphen in text is drawn as a minus sign.
            glyphs.push(match code {
                45 => "minus".to_owned(),
                _ => word.get(1..).unwrap_or_default().to_owned(),
            });
        }
        words.next()?;
        Some(FontEncoding {
            path: path.to_owned(),
            name,
            character_set: character_set(path),
            glyphs,
        })
    }
}

/// The name `iconv` knows an encoding file's character set by.
fn character_set(path: &str) -> String {
    let file = path.rsplit('/').next().unwrap_or(path);
    let known = match file.split('.').next().unwrap_or(file) {
        "ISOLatin1" => "latin1",
        "WinAnsi" => "cp1252",
        "ISOLatin2" => "latin2",
        "ISOLatin7" => "latin7",
        "ISOLatin9" => "latin-9",
        "Greek" => "iso-8859-7",
        "Cyrillic" => "iso-8859-5",
        _ => {
            return path
                .rsplit_once('.')
                .map_or(path, |(stem, _)| stem)
                .to_owned();
        }
    };
    known.to_owned()
}

/// A file of grDevices' `directory`, or the path itself when it is one.
fn installed(directory: &str, file: &str) -> PathBuf {
    if file.contains('/') {
        return PathBuf::from(interp::connections::expand_path(file));
    }
    Path::new(&interp::system::r_home())
        .join("library/grDevices")
        .join(directory)
        .join(file)
}

/// Converts UTF-8 text to a single-byte character set. A character the set lacks becomes the
/// ASCII text closest to it, or a dot, with a warning when `warns`.
unsafe fn to_character_set(text: &[u8], character_set: &str, warns: bool) -> R<Vec<u8>> {
    let Some(mut converter) = Iconv::open("UTF-8", character_set) else {
        return Err(error(format!(
            "unknown encoding '{character_set}' in 'mbcsToSbcs'"
        )));
    };
    let whole = String::from_utf8_lossy(text);
    let mut converted = Vec::with_capacity(text.len());
    let mut rest = text;
    while !rest.is_empty() {
        let mut buffer = vec![0; 2 * rest.len() + 8];
        let (written, outcome) = converter.convert(&mut rest, &mut buffer);
        converted.extend_from_slice(&buffer[..written]);
        if outcome.is_ok() || rest.is_empty() {
            continue;
        }
        converter.reset();
        let next = match std::str::from_utf8(rest) {
            Ok(valid) => valid.chars().next(),
            Err(invalid) => std::str::from_utf8(&rest[..invalid.valid_up_to()])
                .ok()
                .and_then(|valid| valid.chars().next()),
        };
        let Some(character) = next else {
            if warns {
                warn(&format!(
                    "conversion failure on '{whole}' in 'mbcsToSbcs': dot substituted for <{:02x}>",
                    rest[0]
                ))?;
            }
            converted.push(b'.');
            rest = &rest[1..];
            continue;
        };
        rest = &rest[character.len_utf8()..];
        let code = character as u32;
        match substitute(character, character_set) {
            Some(closest) => {
                if warns {
                    warn(&format!(
                        "for '{whole}' in 'mbcsToSbcs': {} substituted for {character} (U+{code:04X})",
                        String::from_utf8_lossy(closest)
                    ))?;
                }
                converted.extend_from_slice(closest);
            }
            None => {
                if warns {
                    warn(&format!(
                        "conversion failure on '{whole}' in 'mbcsToSbcs': for {character} (U+{code:04X})"
                    ))?;
                }
                converted.push(b'.');
            }
        }
    }
    Ok(converted)
}

/// What stands for a character that a single-byte character set lacks.
fn substitute(character: char, character_set: &str) -> Option<&'static [u8]> {
    Some(match character {
        '\u{2030}' => b"o/oo",
        '\u{33C2}' => b"a.m.",
        '\u{33D8}' => b"p.m.",
        '\u{FB03}' => b"ffi",
        '\u{FB04}' => b"ffl",
        '\u{2194}' => b"<->",
        '\u{21D4}' => b"<=>",
        '\u{22D8}' => b"<<<",
        '\u{22D9}' => b">>>",
        '\u{2026}' => b"...",
        // The middle dot, where the set has one.
        '\u{22EF}' => match character_set {
            "latin1" | "latin2" | "latin7" | "latin-9" | "iso-8859-7" | "cp1252" | "cp1253"
            | "cp1257" => b"\xb7\xb7\xb7",
            _ => b"...",
        },
        '\u{2190}' | '\u{FFE9}' => b"<-",
        '\u{2192}'
        | '\u{2794}'
        | '\u{279C}'..='\u{279F}'
        | '\u{27A1}'
        | '\u{27A2}'
        | '\u{FFEB}' => b"->",
        '\u{2260}' => b"/=",
        '\u{226A}' => b"<<",
        '\u{226B}' => b">>",
        '\u{2025}' => b"..",
        '\u{203C}' => b"!!",
        '\u{FB00}' => b"ff",
        '\u{FB01}' => b"fi",
        '\u{FB02}' => b"fl",
        '\u{0152}' => b"OE",
        '\u{0153}' => b"oe",
        '\u{2122}' => b"TM",
        '\u{2264}' => b"<=",
        '\u{2265}' => b">=",
        '\u{2013}' | '\u{2014}' | '\u{2212}' => b"-",
        '\u{2018}' | '\u{2019}' => b"'",
        '\u{201C}' | '\u{201D}' => b"\"",
        '\u{2022}' => b".",
        '\u{2605}' | '\u{2737}' => b"*",
        _ => return None,
    })
}

unsafe fn warn(message: &str) -> R<()> {
    interp::conditions::warning(message)
}
