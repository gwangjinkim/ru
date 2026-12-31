//! A direct binding to PCRE2 for `perl = TRUE` patterns.
//!
//! The `pcre2` crate sets `PCRE2_MATCH_INVALID_UTF` only together with `PCRE2_UCP`, which GNU R
//! does not use, so in plain UTF mode every `pcre2_match` call validated the whole subject. A
//! global `gsub` calls it once per match, which made it quadratic: 200,000 replacements in a
//! 1 MB string took two minutes. Subjects here are Rust strings and so always valid UTF-8, which
//! lets every call pass `PCRE2_NO_UTF_CHECK`, as GNU R does after validating its input once.

use {
    crate::values,
    libc::c_void,
    pcre2_sys::{
        PCRE2_CASELESS, PCRE2_ERROR_NOMATCH, PCRE2_INFO_CAPTURECOUNT, PCRE2_INFO_NAMECOUNT,
        PCRE2_INFO_NAMEENTRYSIZE, PCRE2_INFO_NAMETABLE, PCRE2_JIT_COMPLETE, PCRE2_NO_UTF_CHECK,
        PCRE2_UTF, pcre2_code_8, pcre2_code_free_8, pcre2_compile_8,
        pcre2_compile_context_create_8, pcre2_compile_context_free_8, pcre2_get_error_message_8,
        pcre2_get_ovector_pointer_8, pcre2_jit_compile_8, pcre2_jit_stack_8,
        pcre2_jit_stack_assign_8, pcre2_jit_stack_create_8, pcre2_jit_stack_free_8,
        pcre2_maketables_8, pcre2_maketables_free_8, pcre2_match_8, pcre2_match_context_8,
        pcre2_match_context_create_8, pcre2_match_context_free_8, pcre2_match_data_8,
        pcre2_match_data_create_from_pattern_8, pcre2_match_data_free_8, pcre2_pattern_info_8,
        pcre2_set_character_tables_8,
    },
    smallvec::SmallVec,
    std::{
        cell::{Cell, RefCell},
        ptr::{self, NonNull},
    },
};

/// A compiled pattern with the match state every search through it reuses. Matching never
/// re-enters itself, so one match data block serves every search.
pub(crate) struct PerlRegex {
    code: NonNull<pcre2_code_8>,
    context: NonNull<pcre2_match_context_8>,
    data: NonNull<pcre2_match_data_8>,
    stack: Option<NonNull<pcre2_jit_stack_8>>,
    /// The number of groups, counting the whole match as group 0.
    groups: usize,
    names: Vec<Option<String>>,
    /// The locale's character tables, for a pattern that matches bytes.
    tables: Option<NonNull<u8>>,
    /// The text last searched by such a pattern, as bytes.
    subject: RefCell<ByteSubject>,
    /// The address and the length of the text last tested for ASCII, and the answer.
    ascii: Cell<((usize, usize), bool)>,
}

/// A text whose bytes past ASCII are stand-ins (see [`values::escape_high_bytes`]), as the bytes
/// they stand for.
#[derive(Default)]
struct ByteSubject {
    /// The address and the length of the text.
    text: (usize, usize),
    bytes: Vec<u8>,
    /// Where each byte's character starts in the text, and the text's length.
    starts: Vec<usize>,
}

impl ByteSubject {
    fn new(text: &str) -> ByteSubject {
        let mut subject = ByteSubject {
            text: (text.as_ptr() as usize, text.len()),
            ..ByteSubject::default()
        };
        for (start, character) in text.char_indices() {
            match values::escaped_byte(character) {
                Some(byte) => {
                    subject.bytes.push(byte);
                    subject.starts.push(start);
                }
                None => {
                    let encoded = &text.as_bytes()[start..start + character.len_utf8()];
                    subject.bytes.extend_from_slice(encoded);
                    subject.starts.extend(start..start + encoded.len());
                }
            }
        }
        subject.starts.push(text.len());
        subject
    }
}

/// Whether the locale gives any byte past ASCII a class, which a pattern that matches bytes must
/// then know. A UTF-8 locale gives them none in glibc, and Latin-1's classes on a Mac.
pub(crate) fn high_bytes_have_classes() -> bool {
    // SAFETY: the functions take any value of an `unsigned char`.
    (0x80..=0xFF).any(|byte| unsafe {
        libc::isprint(byte) != 0 || libc::iscntrl(byte) != 0 || libc::isspace(byte) != 0
    })
}

/// Why a pattern failed to compile: PCRE2's message and the byte offset it points at.
pub(crate) struct CompileError {
    pub(crate) message: String,
    pub(crate) offset: usize,
}

/// GNU R's default `R_PCRE_JIT_STACK_MAXSIZE`, 64 MB; PCRE2's own 32 KB fails on a long subject
/// such as 5,000 repeats of `(a|b)+`.
const JIT_STACK_MAX: usize = 64 * 1024 * 1024;
const JIT_STACK_START: usize = 32 * 1024;

impl PerlRegex {
    /// Compiles `pattern` in UTF mode, caseless when asked, and JIT-compiled when PCRE2 supports
    /// it, as GNU R's `R_pcre2_prepare` does.
    pub(crate) fn new(pattern: &str, caseless: bool) -> Result<PerlRegex, CompileError> {
        Self::compile(pattern.as_bytes(), PCRE2_UTF, caseless, None)
    }

    /// Compiles `pattern` to match bytes with the locale's character tables. Bytes past ASCII are
    /// stand-ins in the pattern and in the texts it searches.
    pub(crate) fn for_bytes(pattern: &str, caseless: bool) -> Result<PerlRegex, CompileError> {
        let bytes = ByteSubject::new(pattern);
        // SAFETY: a null general context selects the default allocator.
        let tables = NonNull::new(unsafe { pcre2_maketables_8(ptr::null_mut()) }.cast_mut());
        Self::compile(&bytes.bytes, 0, caseless, tables).map_err(|error| CompileError {
            offset: bytes.starts[error.offset.min(bytes.bytes.len())],
            ..error
        })
    }

    fn compile(
        pattern: &[u8],
        mode: u32,
        caseless: bool,
        tables: Option<NonNull<u8>>,
    ) -> Result<PerlRegex, CompileError> {
        let options = mode | if caseless { PCRE2_CASELESS } else { 0 };
        let mut error_code = 0;
        let mut offset = 0;
        // SAFETY: the pattern pointer and length describe a live string, a null compile context
        // selects PCRE2's defaults, and the tables outlive the code (see `Drop`).
        let code = unsafe {
            let context = match tables {
                Some(tables) => {
                    let context = pcre2_compile_context_create_8(ptr::null_mut());
                    if !context.is_null() {
                        pcre2_set_character_tables_8(context, tables.as_ptr());
                    }
                    context
                }
                None => ptr::null_mut(),
            };
            let code = pcre2_compile_8(
                pattern.as_ptr(),
                pattern.len(),
                options,
                &mut error_code,
                &mut offset,
                context,
            );
            pcre2_compile_context_free_8(context);
            code
        };
        let Some(code) = NonNull::new(code) else {
            // SAFETY: the tables were made for this pattern, which does not exist.
            unsafe { free_tables(tables) };
            return Err(CompileError {
                message: error_message(error_code),
                offset,
            });
        };
        // SAFETY: `code` is a live compiled pattern; each allocation is checked and freed by
        // `Drop` or below when a later one fails.
        unsafe {
            let jit = pcre2_jit_compile_8(code.as_ptr(), PCRE2_JIT_COMPLETE) == 0;
            let context = NonNull::new(pcre2_match_context_create_8(ptr::null_mut()));
            let data = NonNull::new(pcre2_match_data_create_from_pattern_8(
                code.as_ptr(),
                ptr::null_mut(),
            ));
            let (Some(context), Some(data)) = (context, data) else {
                if let Some(context) = context {
                    pcre2_match_context_free_8(context.as_ptr());
                }
                if let Some(data) = data {
                    pcre2_match_data_free_8(data.as_ptr());
                }
                pcre2_code_free_8(code.as_ptr());
                return Err(CompileError {
                    message: "out of memory".to_owned(),
                    offset: 0,
                });
            };
            let stack = if jit {
                NonNull::new(pcre2_jit_stack_create_8(
                    JIT_STACK_START,
                    JIT_STACK_MAX,
                    ptr::null_mut(),
                ))
            } else {
                None
            };
            if let Some(stack) = stack {
                pcre2_jit_stack_assign_8(context.as_ptr(), None, stack.as_ptr() as *mut c_void);
            }
            let mut regex = PerlRegex {
                code,
                context,
                data,
                stack,
                groups: 1,
                names: Vec::new(),
                tables,
                subject: RefCell::default(),
                ascii: Cell::default(),
            };
            regex.groups = regex.info(PCRE2_INFO_CAPTURECOUNT) + 1;
            regex.names = regex.read_names();
            Ok(regex)
        }
    }

    /// The number of groups, counting the whole match as group 0.
    pub(crate) fn groups(&self) -> usize {
        self.groups
    }

    /// Each group's name, `None` for group 0 and for an unnamed group.
    pub(crate) fn names(&self) -> &[Option<String>] {
        &self.names
    }

    /// The first match at or after byte `from`, as a byte range.
    pub(crate) fn find_at(
        &self,
        subject: &str,
        from: usize,
    ) -> Result<Option<(usize, usize)>, String> {
        if self.tables.is_some() && !self.is_ascii(subject, from) {
            let groups = self.search_bytes(subject, from)?;
            return Ok(groups.and_then(|groups| groups.first().copied().flatten()));
        }
        let Some(ovector) = self.search(subject.as_bytes(), from)? else {
            return Ok(None);
        };
        Ok(ovector.into_iter().next().flatten())
    }

    /// The first match at or after byte `from`, with every group's byte range.
    pub(crate) fn captures_at(
        &self,
        subject: &str,
        from: usize,
    ) -> Result<Option<SmallVec<[Option<(usize, usize)>; 4]>>, String> {
        if self.tables.is_some() && !self.is_ascii(subject, from) {
            return self.search_bytes(subject, from);
        }
        Ok(self
            .search(subject.as_bytes(), from)?
            .map(|groups| groups.collect()))
    }

    /// Whether `text` is ASCII, whose bytes stand for themselves. A search that starts inside a
    /// text uses the answer of the one from its beginning, because `gsub` starts one at every
    /// match.
    fn is_ascii(&self, text: &str, from: usize) -> bool {
        let key = (text.as_ptr() as usize, text.len());
        let (known, ascii) = self.ascii.get();
        if from != 0 && known == key {
            return ascii;
        }
        let ascii = text.is_ascii();
        self.ascii.set((key, ascii));
        ascii
    }

    /// Searches the bytes that `text` stands for. A search that starts inside a text follows one
    /// from its beginning, whose bytes it uses again.
    fn search_bytes(
        &self,
        text: &str,
        from: usize,
    ) -> Result<Option<SmallVec<[Option<(usize, usize)>; 4]>>, String> {
        let mut subject = self.subject.borrow_mut();
        if from == 0 || subject.text != (text.as_ptr() as usize, text.len()) {
            *subject = ByteSubject::new(text);
        }
        let from = subject.starts.partition_point(|&start| start < from);
        let starts = &subject.starts;
        Ok(self.search(&subject.bytes, from)?.map(|groups| {
            groups
                .map(|group| group.map(|(start, end)| (starts[start], starts[end])))
                .collect()
        }))
    }

    /// Runs one search and returns the group ranges it set, read lazily from the match data.
    fn search(
        &self,
        subject: &[u8],
        from: usize,
    ) -> Result<Option<impl Iterator<Item = Option<(usize, usize)>> + '_>, String> {
        // SAFETY: a pattern in UTF mode searches the bytes of a `str`, which are valid UTF-8 as
        // `PCRE2_NO_UTF_CHECK` requires; `from` is at most the subject's length.
        let result = unsafe {
            pcre2_match_8(
                self.code.as_ptr(),
                subject.as_ptr(),
                subject.len(),
                from.min(subject.len()),
                PCRE2_NO_UTF_CHECK,
                self.data.as_ptr(),
                self.context.as_ptr(),
            )
        };
        if result == PCRE2_ERROR_NOMATCH {
            return Ok(None);
        }
        if result < 0 {
            return Err(error_message(result));
        }
        // SAFETY: the match data was created from this pattern, so its ovector holds a start
        // and an end for every group.
        let ovector = unsafe {
            std::slice::from_raw_parts(
                pcre2_get_ovector_pointer_8(self.data.as_ptr()),
                self.groups * 2,
            )
        };
        Ok(Some(ovector.chunks_exact(2).map(|pair| match *pair {
            [start, end] if start != usize::MAX => Some((start, end)),
            _ => None,
        })))
    }

    unsafe fn info(&self, what: u32) -> usize {
        let mut value: u32 = 0;
        // SAFETY: every query this module makes returns a `uint32_t`.
        let status = unsafe {
            pcre2_pattern_info_8(
                self.code.as_ptr(),
                what,
                &mut value as *mut u32 as *mut c_void,
            )
        };
        if status == 0 { value as usize } else { 0 }
    }

    /// Reads the name table: fixed-size entries of a big-endian group number followed by the
    /// NUL-terminated name.
    unsafe fn read_names(&self) -> Vec<Option<String>> {
        let mut names = vec![None; self.groups];
        // SAFETY: the counts come from the same pattern as the table they describe.
        unsafe {
            let count = self.info(PCRE2_INFO_NAMECOUNT);
            let size = self.info(PCRE2_INFO_NAMEENTRYSIZE);
            let mut table: *const u8 = ptr::null();
            let status = pcre2_pattern_info_8(
                self.code.as_ptr(),
                PCRE2_INFO_NAMETABLE,
                &mut table as *mut *const u8 as *mut c_void,
            );
            if status != 0 || table.is_null() || size < 3 {
                return names;
            }
            let table = std::slice::from_raw_parts(table, count * size);
            for entry in table.chunks_exact(size) {
                let group = (entry[0] as usize) << 8 | entry[1] as usize;
                let name = &entry[2..];
                let name = &name[..name
                    .iter()
                    .position(|&byte| byte == 0)
                    .unwrap_or(name.len())];
                if let Some(slot) = names.get_mut(group) {
                    *slot = Some(String::from_utf8_lossy(name).into_owned());
                }
            }
        }
        names
    }
}

impl Drop for PerlRegex {
    fn drop(&mut self) {
        // SAFETY: each pointer was allocated by `new` and is freed exactly once here.
        unsafe {
            pcre2_match_data_free_8(self.data.as_ptr());
            pcre2_match_context_free_8(self.context.as_ptr());
            if let Some(stack) = self.stack {
                pcre2_jit_stack_free_8(stack.as_ptr());
            }
            pcre2_code_free_8(self.code.as_ptr());
            free_tables(self.tables);
        }
    }
}

/// # Safety
/// `pcre2_maketables_8` made the tables with a null context, and no compiled pattern uses them.
unsafe fn free_tables(tables: Option<NonNull<u8>>) {
    if let Some(tables) = tables {
        unsafe { pcre2_maketables_free_8(ptr::null_mut(), tables.as_ptr()) };
    }
}

fn error_message(code: i32) -> String {
    let mut buffer = [0u8; 256];
    // SAFETY: the buffer and its length describe writable memory.
    let length = unsafe { pcre2_get_error_message_8(code, buffer.as_mut_ptr(), buffer.len()) };
    match usize::try_from(length) {
        Ok(length) => String::from_utf8_lossy(&buffer[..length.min(buffer.len())]).into_owned(),
        Err(_) => format!("PCRE2 error {code}"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A pattern for bytes sees each stand-in as one byte, and answers with places in the text.
    #[test]
    fn bytes_match_through_their_stand_ins() {
        let text = values::escape_high_bytes(b"a\xE9 \xFFb\xE9").into_owned();
        let pattern = values::escape_high_bytes(b"(\xFF)(b)").into_owned();
        let regex = PerlRegex::for_bytes(&pattern, false).ok().unwrap();
        let start = 1 + 4 + 1;
        assert_eq!(regex.find_at(&text, 0), Ok(Some((start, start + 5))));
        let groups = regex.captures_at(&text, 0).unwrap().unwrap();
        assert_eq!(
            groups.as_slice(),
            [
                Some((start, start + 5)),
                Some((start, start + 4)),
                Some((start + 4, start + 5))
            ]
        );
        let other = PerlRegex::for_bytes("[^a-z ]", false).ok().unwrap();
        let mut found = Vec::new();
        let mut from = 0;
        while let Some((begin, end)) = other.find_at(&text, from).unwrap() {
            found.push(begin);
            from = end;
        }
        assert_eq!(found, [1, start, start + 5]);
        assert!(PerlRegex::for_bytes("(", false).is_err());
    }
}
