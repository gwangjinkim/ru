// SPDX-License-Identifier: GPL-2.0-or-later
//
// This file is a modified translation into Rust of GNU R's C source, and keeps its copyright
// notice:
//
// GNU R: src/main/Renviron.c
//     Copyright (C) 1997-2025   The R Core Team
//
// This file is free software: you can redistribute it and/or modify it under the terms of the
// GNU General Public License as published by the Free Software Foundation, either version 2 of
// the License, or (at your option) any later version. It is distributed in the hope that it will
// be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
// FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License in LICENSE at the
// repository root.

//! `Renviron` files: `NAME=value` lines where `${VAR-default}` and `${VAR:-default}` expand, for
//! the start of a session and for `readRenviron()`.

/// The most bytes a line may have.
const LINE_LIMIT: usize = 100_000;

/// Calls `set` with every variable of the file at `path`. An empty value sets nothing. The
/// result is `None` when the file cannot be read, and otherwise the warning about lines that
/// were left out, if any were.
pub(crate) fn read(path: &str, mut set: impl FnMut(&str, &str)) -> Option<Option<String>> {
    let bytes = std::fs::read(path).ok()?;
    let text = String::from_utf8_lossy(&bytes);
    let mut invalid = String::new();
    for line in text.split('\n') {
        let too_long = line.len() >= LINE_LIMIT - 1;
        let line = trim(line);
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        let Some((name, value)) = line.split_once('=').filter(|_| !too_long) else {
            invalid.push_str("\n      ");
            invalid.push_str(line);
            if too_long {
                invalid.push_str(" (too long)");
            }
            continue;
        };
        let (name, value) = (trim(name), expand(trim(value)));
        if !name.is_empty() && !value.is_empty() {
            set(name, &unquoted(&value));
        }
    }
    Some((!invalid.is_empty()).then(|| {
        format!("\n   File {path} contains invalid line(s){invalid}\n   They were ignored\n")
    }))
}

fn trim(text: &str) -> &str {
    text.trim_matches(|character: char| character.is_ascii_whitespace() || character == '\x0b')
}

/// Replaces each `${...}` in `value`.
fn expand(value: &str) -> String {
    let mut result = String::new();
    let mut rest = value;
    while let Some(start) = rest.find('$') {
        // The first `$` that starts no term ends the search, as in GNU R.
        let Some(after) = rest[start..].strip_prefix("${") else {
            break;
        };
        let Some(end) = closing_brace(after) else {
            break;
        };
        result.push_str(&rest[..start]);
        result.push_str(&term(&after[..end]));
        rest = &after[end + 1..];
    }
    result.push_str(rest);
    result
}

/// Where the brace that `text` leaves open closes.
fn closing_brace(text: &str) -> Option<usize> {
    let mut depth = 0;
    for (index, character) in text.char_indices() {
        match character {
            '{' => depth += 1,
            '}' if depth == 0 => return Some(index),
            '}' => depth -= 1,
            _ => {}
        }
    }
    None
}

/// The value of `${inner}`. A default is a term of its own only when it is nothing but one.
fn term(inner: &str) -> String {
    let inner = trim(inner);
    let (name, default, skips_empty) = match inner.find('-') {
        Some(dash) if dash > 1 && inner[..dash].ends_with(':') => {
            (&inner[..dash - 1], &inner[dash + 1..], true)
        }
        Some(dash) => (&inner[..dash], &inner[dash + 1..], false),
        None => (inner, "", false),
    };
    if let Ok(value) = std::env::var(name)
        && !(skips_empty && value.is_empty())
    {
        return value;
    }
    match default
        .strip_prefix("${")
        .and_then(|nested| nested.strip_suffix('}'))
    {
        Some(nested) => term(nested),
        None => default.to_owned(),
    }
}

/// Removes the quotes around sections of `value`, and the backslashes outside them.
fn unquoted(value: &str) -> String {
    let mut result = String::new();
    let mut quote = None;
    let mut previous = '\0';
    let mut characters = value.chars().peekable();
    while let Some(character) = characters.next() {
        let next = characters.peek().copied();
        match quote {
            None if matches!(character, '"' | '\'') && previous != '\\' => quote = Some(character),
            None if character == '\\' => {
                if next == Some('\\') {
                    result.push(character);
                }
            }
            Some(open) if character == open && previous != '\\' => quote = None,
            Some(open) if character == '\\' && next == Some(open) => {}
            _ => result.push(character),
        }
        previous = character;
    }
    result
}
