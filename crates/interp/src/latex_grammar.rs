//! The LaTeX grammar `tools::parseLatex` reads since it knows macros that define others:
//! `\newcommand` and `\def` take their arguments apart without looking for environments in
//! them, brackets are tokens, `$$` opens displayed math, and a syntax error is an R error
//! that says where the offending token starts.
//!
//! Tokens, positions and the pushback of characters follow GNU R's lexer step by step, because
//! the parser steers the lexer while it reads: a finished definition puts a mark back into the
//! input, and `\end{document}` puts the end of the input there.

use super::latex::{Node, NodeKind, Position};

const END: i32 = -1;
/// Not a character: marks where the last argument of a definition ends.
const END_OF_ARGUMENTS: i32 = 0xFFFE;
/// How many characters GNU R's lexer can put back, whose positions it remembers.
const PUSHBACK: usize = 30;

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Definition {
    Verbatim,
    Command,
    Environment,
}

#[derive(Clone, Copy, PartialEq, Debug)]
enum Kind {
    EndOfInput,
    Macro,
    Text,
    Comment,
    Begin,
    End,
    Verb,
    NewEnvironment,
    NewCommand,
    LetOrDef,
    EndOfArguments,
    TwoDollars,
    Character(u8),
}

impl Kind {
    /// The token's name in GNU R's messages.
    fn name(self) -> String {
        match self {
            Kind::EndOfInput => "END_OF_INPUT",
            Kind::Macro => "MACRO",
            Kind::Text => "TEXT",
            Kind::Comment => "COMMENT",
            Kind::Begin => "BEGIN",
            Kind::End => "END",
            Kind::Verb => "VERB",
            Kind::NewEnvironment => "NEWENV",
            Kind::NewCommand => "NEWCMD",
            Kind::LetOrDef => "LET_OR_DEF",
            Kind::EndOfArguments => "END_OF_ARGS",
            Kind::TwoDollars => "TWO_DOLLARS",
            Kind::Character(character) => return format!("'{}'", character as char),
        }
        .to_owned()
    }
}

struct Token {
    kind: Kind,
    text: String,
    first: Position,
    last: Position,
}

/// What a definition's or a formula's contents change in the lexer.
#[derive(Clone, Copy, Default)]
struct Mode {
    /// How many arguments of a definition are still to come.
    arguments: u32,
    ignores_keywords: bool,
    braces: i32,
    brackets: i32,
    in_math: bool,
    /// Whether an `=` may stand before the next argument, as in `\let\a=\b`.
    optional_equals: bool,
}

pub struct Grammar<'a> {
    input: &'a [u8],
    index: usize,
    pushed: Vec<i32>,
    /// Where the next character is, and where each of the last characters read was.
    line: i32,
    column: i32,
    byte: i32,
    before: [Position; PUSHBACK],
    before_at: usize,
    mode: Mode,
    /// `\end{name}` while the contents of a verbatim environment are next.
    verbatim_end: Option<String>,
    verbatim: &'a [String],
    keywords: &'a [(String, Definition)],
    /// Called with each token's position, name and text when `verbose = TRUE`.
    trace: Option<fn(&str)>,
    /// Where the token read last starts, which an error names.
    first: Position,
}

/// The message of a syntax error, with its location.
pub type Parsed<T> = Result<T, String>;

const START: Position = Position {
    line: 1,
    byte: 1,
    last_byte: 1,
    column: 1,
};

impl<'a> Grammar<'a> {
    pub fn new(
        text: &'a str,
        verbatim: &'a [String],
        keywords: &'a [(String, Definition)],
        trace: Option<fn(&str)>,
    ) -> Grammar<'a> {
        Grammar {
            input: text.as_bytes(),
            index: 0,
            pushed: Vec::new(),
            line: 1,
            column: 1,
            byte: 1,
            before: [START; PUSHBACK],
            before_at: 0,
            mode: Mode::default(),
            verbatim_end: None,
            verbatim,
            keywords,
            trace,
            first: START,
        }
    }

    /// The top-level nodes, and where the end of the input was read.
    pub fn parse(&mut self) -> Parsed<(Vec<Node>, Position)> {
        let (nodes, closing) = self.items(false)?;
        match closing.kind {
            Kind::EndOfInput => Ok((nodes, closing.last)),
            _ => Err(self.unexpected(&closing, None)),
        }
    }

    /// The nodes up to the first token that starts none, and that token. A formula's contents
    /// hold no other formula.
    fn items(&mut self, in_formula: bool) -> Parsed<(Vec<Node>, Token)> {
        let mut nodes = Vec::new();
        loop {
            let token = self.token()?;
            let first = token.first;
            let leaf = |tag, token: Token| Node {
                kind: NodeKind::Leaf {
                    tag,
                    text: token.text,
                },
                first: token.first,
                last: token.last,
            };
            nodes.push(match token.kind {
                Kind::Text => {
                    self.argument(Some(&token.text));
                    leaf("TEXT", token)
                }
                Kind::Character(b'[' | b']') => leaf("TEXT", token),
                Kind::Comment => leaf("COMMENT", token),
                Kind::Macro => {
                    self.argument(None);
                    leaf("MACRO", token)
                }
                Kind::Verb => leaf("VERB", token),
                Kind::Begin => self.environment(first)?,
                Kind::Character(b'{') => {
                    let (children, closing) = self.items(false)?;
                    if closing.kind != Kind::Character(b'}') {
                        return Err(self.unexpected(&closing, None));
                    }
                    self.argument(None);
                    Node {
                        kind: NodeKind::Group {
                            tag: "BLOCK",
                            children,
                        },
                        first,
                        last: closing.last,
                    }
                }
                Kind::NewCommand | Kind::NewEnvironment | Kind::LetOrDef => {
                    let mode = Mode {
                        arguments: if token.kind == Kind::NewEnvironment {
                            3
                        } else {
                            2
                        },
                        ignores_keywords: true,
                        optional_equals: token.kind == Kind::LetOrDef,
                        ..Mode::default()
                    };
                    let outer = std::mem::replace(&mut self.mode, mode);
                    let (mut children, closing) = self.items(false)?;
                    if closing.kind != Kind::EndOfArguments || children.is_empty() {
                        return Err(self.unexpected(&closing, None));
                    }
                    self.mode = outer;
                    children.insert(0, leaf("MACRO", token));
                    Node {
                        kind: NodeKind::Group {
                            tag: "DEFINITION",
                            children,
                        },
                        first,
                        last: closing.last,
                    }
                }
                kind @ (Kind::Character(b'$') | Kind::TwoDollars) if !in_formula => {
                    let outer = self.mode;
                    if kind != Kind::TwoDollars {
                        self.mode.braces = 0;
                        self.mode.brackets = 0;
                        self.mode.in_math = true;
                    }
                    let (children, closing) = self.items(true)?;
                    if closing.kind != kind || children.is_empty() {
                        return Err(self.unexpected(&closing, None));
                    }
                    if kind != Kind::TwoDollars {
                        self.mode = outer;
                    }
                    Node {
                        kind: NodeKind::Group {
                            tag: if kind == Kind::TwoDollars {
                                "DISPLAYMATH"
                            } else {
                                "MATH"
                            },
                            children,
                        },
                        first,
                        last: closing.last,
                    }
                }
                _ => return Ok((nodes, token)),
            });
        }
    }

    /// The environment whose `\begin` was read at `first`.
    fn environment(&mut self, first: Position) -> Parsed<Node> {
        self.expect(Kind::Character(b'{'))?;
        let name = self.expect(Kind::Text)?.text;
        self.expect(Kind::Character(b'}'))?;
        if self.verbatim.contains(&name) {
            self.verbatim_end = Some(format!("\\end{{{name}}}"));
        }
        let (children, closing) = self.items(false)?;
        if closing.kind != Kind::End {
            return Err(self.unexpected(&closing, None));
        }
        self.expect(Kind::Character(b'{'))?;
        let end = self.expect(Kind::Text)?.text;
        let last = self.expect(Kind::Character(b'}'))?.last;
        if name != end {
            return Err(self.failure(&format!(
                "\\begin{{{name}}} at {}:{} ended by \\end{{{end}}}",
                first.line, first.column
            )));
        }
        if end == "document" {
            self.put_back(END);
        }
        Ok(Node {
            kind: NodeKind::Environment { name, children },
            first,
            last,
        })
    }

    fn expect(&mut self, kind: Kind) -> Parsed<Token> {
        let token = self.token()?;
        if token.kind == kind {
            return Ok(token);
        }
        Err(self.unexpected(&token, Some(kind)))
    }

    fn unexpected(&self, token: &Token, expected: Option<Kind>) -> String {
        let mut message = format!("unexpected {}", token.kind.name());
        if !matches!(token.kind, Kind::Character(_) | Kind::EndOfInput) {
            message.push_str(&format!(" '{}'", token.text));
        }
        if let Some(expected) = expected {
            message.push_str(&format!(", expecting {}", expected.name()));
        }
        self.failure(&message)
    }

    fn failure(&self, message: &str) -> String {
        format!(
            "Parse error at {}:{}: {message}",
            self.first.line, self.first.column
        )
    }

    /// Counts what was read as an argument of the definition being read, unless it is part of
    /// one or only blank text, and marks the end after the last one.
    fn argument(&mut self, text: Option<&str>) {
        let mode = &mut self.mode;
        if mode.arguments == 0 || mode.braces > 0 || mode.brackets > 0 {
            return;
        }
        let mut counts = text.is_none();
        for character in text.unwrap_or_default().bytes() {
            match character {
                b' ' | b'\t' | b'\n' => {}
                b'=' if mode.optional_equals && mode.arguments == 1 => {
                    mode.optional_equals = false;
                }
                _ => {
                    counts = true;
                    break;
                }
            }
        }
        if counts {
            mode.arguments -= 1;
        }
        if mode.arguments == 0 {
            self.put_back(END_OF_ARGUMENTS);
        }
    }

    fn position(&self) -> Position {
        Position {
            line: self.line,
            byte: self.byte,
            last_byte: self.byte,
            column: self.column,
        }
    }

    fn next(&mut self) -> i32 {
        let character = self.pushed.pop().unwrap_or_else(|| {
            let character = self.input.get(self.index).map_or(END, |&byte| byte.into());
            self.index += usize::from(character != END);
            character
        });
        let previous = self.before[self.before_at].column;
        self.before_at = (self.before_at + 1) % PUSHBACK;
        self.before[self.before_at] = self.position();
        // The later bytes of a character share its column.
        if (0x80..=0xBF).contains(&character) {
            self.column -= 1;
            self.before[self.before_at].column = previous;
        }
        match character {
            END => return END,
            0x0A => {
                self.line += 1;
                self.column = 1;
                self.byte = 1;
            }
            _ => {
                self.column += 1;
                self.byte += 1;
            }
        }
        if character == i32::from(b'\t') {
            self.column = ((self.column + 6) & !7) + 1;
        }
        character
    }

    fn put_back(&mut self, character: i32) {
        let position = self.before[self.before_at];
        self.line = position.line;
        self.byte = position.byte;
        self.column = position.column;
        self.before_at = (self.before_at + PUSHBACK - 1) % PUSHBACK;
        if self.pushed.len() < PUSHBACK - 2 {
            self.pushed.push(character);
        }
    }

    fn token(&mut self) -> Parsed<Token> {
        self.first = self.position();
        let mut text = Vec::new();
        let kind = self.read(&mut text)?;
        let token = Token {
            kind,
            text: String::from_utf8_lossy(&text).into_owned(),
            first: self.first,
            last: self.before[self.before_at],
        };
        if let Some(trace) = self.trace {
            let mut line = format!("{}:{}: {}", self.first.line, self.first.column, kind.name());
            if !matches!(kind, Kind::Character(_) | Kind::EndOfInput) {
                line.push_str(&format!(": {}", token.text));
            }
            line.push('\n');
            trace(&line);
        }
        Ok(token)
    }

    /// Reads one token into `text` and gives its kind.
    fn read(&mut self, text: &mut Vec<u8>) -> Parsed<Kind> {
        if let Some(end) = self.verbatim_end.take() {
            return self.verbatim_contents(&end, text);
        }
        let character = self.next();
        let Ok(byte) = u8::try_from(character) else {
            return Ok(match character {
                END => Kind::EndOfInput,
                _ => Kind::EndOfArguments,
            });
        };
        match byte {
            b'%' => {
                text.push(byte);
                loop {
                    match u8::try_from(self.next()) {
                        Ok(byte) => text.push(byte),
                        Err(_) => {
                            self.put_back(END);
                            break;
                        }
                    }
                    if text.last() == Some(&b'\n') {
                        break;
                    }
                }
                return Ok(Kind::Comment);
            }
            b'\\' => return self.markup(text),
            b'{' => self.mode.braces += 1,
            b'}' => self.mode.braces -= 1,
            b'[' | b']' => {
                self.mode.brackets += if byte == b'[' { 1 } else { -1 };
                text.push(byte);
            }
            b'$' => {
                if self.mode.arguments > 0 {
                    text.push(byte);
                    return Ok(Kind::Text);
                }
                if !self.mode.in_math {
                    let next = self.next();
                    if next == i32::from(b'$') {
                        // GNU R's token carries the text of the token before it, which only a
                        // syntax error at it would show.
                        return Ok(Kind::TwoDollars);
                    }
                    self.put_back(next);
                }
            }
            _ => {
                let mut character = character;
                while let Ok(byte) = u8::try_from(character)
                    && !matches!(byte, b'\\' | b'%' | b'{' | b'}' | b'[' | b']' | b'$')
                {
                    text.push(byte);
                    character = self.next();
                }
                self.put_back(character);
                return Ok(Kind::Text);
            }
        }
        Ok(Kind::Character(byte))
    }

    /// Reads the macro whose backslash was read.
    fn markup(&mut self, text: &mut Vec<u8>) -> Parsed<Kind> {
        text.push(b'\\');
        let mut character = self.next();
        while let Ok(byte) = u8::try_from(character)
            && byte.is_ascii_alphabetic()
        {
            text.push(byte);
            character = self.next();
        }
        if text.len() == 1 {
            // One character other than a letter, with all its bytes.
            if let Ok(byte) = u8::try_from(character) {
                text.push(byte);
                while matches!(self.input.get(self.index), Some(0x80..=0xBF))
                    && self.pushed.is_empty()
                    && byte >= 0xC0
                {
                    if let Ok(byte) = u8::try_from(self.next()) {
                        text.push(byte);
                    }
                }
            }
            return Ok(Kind::Macro);
        }
        let kind = match &text[..] {
            _ if self.mode.ignores_keywords => Kind::Macro,
            b"\\begin" => Kind::Begin,
            b"\\end" => Kind::End,
            b"\\verb" => {
                let delimiter = character;
                while let Ok(byte) = u8::try_from(character) {
                    text.push(byte);
                    character = self.next();
                    if character == delimiter {
                        text.extend(u8::try_from(delimiter));
                        break;
                    }
                }
                return Ok(Kind::Verb);
            }
            b"\\let" | b"\\def" => Kind::LetOrDef,
            name => match self
                .keywords
                .iter()
                .find(|(keyword, _)| keyword.as_bytes() == name)
            {
                Some((_, Definition::Verbatim)) => return self.braced_verbatim(character, text),
                Some((_, Definition::Command)) => Kind::NewCommand,
                Some((_, Definition::Environment)) => Kind::NewEnvironment,
                None => Kind::Macro,
            },
        };
        if character != i32::from(b' ') {
            self.put_back(character);
        }
        Ok(kind)
    }

    /// Reads the braced argument of a macro such as `\Sexpr`, which is no LaTeX, from its first
    /// character `character`.
    fn braced_verbatim(&mut self, mut character: i32, text: &mut Vec<u8>) -> Parsed<Kind> {
        let name = String::from_utf8_lossy(text).into_owned();
        while let Ok(byte @ (b' ' | b'\t' | b'\n')) = u8::try_from(character) {
            text.push(byte);
            character = self.next();
        }
        let mut depth = 1;
        while depth > 0 {
            text.extend(u8::try_from(character));
            character = self.next();
            match character {
                END => {
                    return Err(
                        self.failure(&format!("unexpected END_OF_INPUT\n'{name}' is still open"))
                    );
                }
                0x7B => depth += 1,
                0x7D => depth -= 1,
                _ => {}
            }
        }
        text.push(b'}');
        Ok(Kind::Verb)
    }

    /// Reads the contents of a verbatim environment up to `end`.
    fn verbatim_contents(&mut self, end: &str, text: &mut Vec<u8>) -> Parsed<Kind> {
        let end = end.as_bytes();
        let mut matched = 0;
        let mut character = self.next();
        while let Ok(byte) = u8::try_from(character)
            && matched < end.len()
        {
            text.push(byte);
            matched = if byte == end[matched] { matched + 1 } else { 0 };
            character = self.next();
        }
        if matched < end.len() {
            // GNU R reads empty contents for ever here.
            return Ok(Kind::EndOfInput);
        }
        self.put_back(character);
        for &byte in end.iter().rev() {
            self.put_back(byte.into());
        }
        text.truncate(text.len() - end.len());
        Ok(Kind::Verb)
    }
}
