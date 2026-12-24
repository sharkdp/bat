use std::borrow::Cow;

use unicode_width::UnicodeWidthStr;

use crate::{
    nonprintable_notation::NonprintableNotation,
    vscreen::{has_ansi_introducer, EscapeSequenceOffsets, EscapeSequenceOffsetsIterator},
};

const SPACES: &str = "                                                                ";
const BOX_DASHES: &str = "────────────────────────────────────────────────────────────────";

#[inline]
fn push_repeated_spaces(buf: &mut String, mut count: usize) {
    while count > 0 {
        let n = count.min(SPACES.len());
        buf.push_str(&SPACES[..n]);
        count -= n;
    }
}

#[inline]
fn push_repeated_dashes(buf: &mut String, mut count: usize) {
    const DASH_CHARS: usize = 64;
    while count > 0 {
        let n = count.min(DASH_CHARS);
        buf.push_str(&BOX_DASHES[..n * 3]);
        count -= n;
    }
}

/// Expand tabs like an ANSI-enabled expand(1), emitting at most `max_spaces`
/// spaces per tab so a huge `--tabs` value cannot allocate unbounded output.
pub(crate) fn expand_tabs<'a>(
    line: &'a str,
    width: usize,
    max_spaces: usize,
    cursor: &mut usize,
) -> Cow<'a, str> {
    if !has_ansi_introducer(line) {
        if !line.as_bytes().contains(&b'\t') {
            *cursor += UnicodeWidthStr::width(line);
            return Cow::Borrowed(line);
        }

        let mut buffer = String::with_capacity(line.len() + 16);
        let mut rest = line;
        while let Some(index) = rest.find('\t') {
            if index > 0 {
                *cursor += UnicodeWidthStr::width(&rest[..index]);
                buffer.push_str(&rest[..index]);
            }
            let spaces = (width - (*cursor % width)).min(max_spaces);
            *cursor += spaces;
            push_repeated_spaces(&mut buffer, spaces);
            rest = &rest[index + 1..];
        }
        *cursor += UnicodeWidthStr::width(rest);
        buffer.push_str(rest);
        return Cow::Owned(buffer);
    }

    let mut buffer = String::with_capacity(line.len() * 2);

    for seq in EscapeSequenceOffsetsIterator::new(line) {
        match seq {
            EscapeSequenceOffsets::Text { .. } => {
                let mut text = &line[seq.index_of_start()..seq.index_past_end()];
                while let Some(index) = text.find('\t') {
                    // Add previous text. `index` is a byte offset, but `cursor`
                    // counts terminal columns, so the width of the text has to
                    // be measured rather than taken from its length.
                    if index > 0 {
                        *cursor += UnicodeWidthStr::width(&text[0..index]);
                        buffer.push_str(&text[0..index]);
                    }

                    // Add tab.
                    let spaces = (width - (*cursor % width)).min(max_spaces);
                    *cursor += spaces;
                    push_repeated_spaces(&mut buffer, spaces);

                    // Next.
                    text = &text[index + 1..text.len()];
                }

                *cursor += UnicodeWidthStr::width(text);
                buffer.push_str(text);
            }
            _ => {
                // Copy the ANSI escape sequence.
                buffer.push_str(&line[seq.index_of_start()..seq.index_past_end()])
            }
        }
    }

    Cow::Owned(buffer)
}

#[cfg(test)]
fn try_parse_utf8_char(input: &[u8]) -> Option<(char, usize)> {
    let str_from_utf8 = |seq| std::str::from_utf8(seq).ok();

    let decoded = input
        .get(0..1)
        .and_then(str_from_utf8)
        .map(|c| (c, 1))
        .or_else(|| input.get(0..2).and_then(str_from_utf8).map(|c| (c, 2)))
        .or_else(|| input.get(0..3).and_then(str_from_utf8).map(|c| (c, 3)))
        .or_else(|| input.get(0..4).and_then(str_from_utf8).map(|c| (c, 4)));

    decoded.map(|(seq, n)| (seq.chars().next().unwrap(), n))
}

pub fn replace_nonprintable(
    input: &[u8],
    tab_width: usize,
    terminal_width: usize,
    nonprintable_notation: NonprintableNotation,
) -> String {
    const HEX: &[u8; 16] = b"0123456789ABCDEF";
    let mut output = String::with_capacity(input.len() + input.len() / 8);

    let tab_width = if tab_width == 0 { 4 } else { tab_width };
    // A tab placeholder can never be wider than the terminal, so a huge `--tabs`
    // value must not allocate a placeholder of that width. Without this bound,
    // `--tabs=4000000000` made bat reserve gigabytes for a single tab.
    let max_placeholder_width = terminal_width.max(1);
    let mut line_idx = 0;

    for chunk in input.utf8_chunks() {
        let valid = chunk.valid();
        let bytes = valid.as_bytes();
        let mut pos = 0;
        let vlen = bytes.len();

        while pos < vlen {
            let b = bytes[pos];
            // Bulk-copy runs of printable ASCII graphic bytes (0x21..=0x7E).
            if (0x21..=0x7E).contains(&b) {
                let start = pos;
                pos += 1;
                while pos < vlen && (0x21..=0x7E).contains(&bytes[pos]) {
                    pos += 1;
                }
                output.push_str(&valid[start..pos]);
                line_idx += pos - start;
                continue;
            }

            if b < 0x80 {
                pos += 1;
                line_idx += 1;
                match b {
                    b' ' => output.push('·'),
                    b'\t' => {
                        let tab_stop =
                            (tab_width - ((line_idx - 1) % tab_width)).min(max_placeholder_width);
                        line_idx = 0;
                        if tab_stop == 1 {
                            output.push('↹');
                        } else {
                            output.push('├');
                            push_repeated_dashes(&mut output, tab_stop - 2);
                            output.push('┤');
                        }
                    }
                    b'\n' => {
                        output.push_str(match nonprintable_notation {
                            NonprintableNotation::Caret => "^J\x0A",
                            NonprintableNotation::Unicode => "␊\x0A",
                        });
                        line_idx = 0;
                    }
                    0x00..=0x1F => match nonprintable_notation {
                        NonprintableNotation::Caret => {
                            output.push('^');
                            output.push((0x40 + b) as char);
                        }
                        NonprintableNotation::Unicode => {
                            let replacement_symbol = char::from_u32(0x2400 + u32::from(b)).unwrap();
                            output.push(replacement_symbol);
                        }
                    },
                    0x7F => match nonprintable_notation {
                        NonprintableNotation::Caret => output.push_str("^?"),
                        NonprintableNotation::Unicode => output.push('\u{2421}'),
                    },
                    _ => unreachable!(),
                }
            } else {
                let chr = valid[pos..].chars().next().unwrap();
                pos += chr.len_utf8();
                line_idx += 1;
                output.extend(chr.escape_unicode());
            }
        }

        for &bad in chunk.invalid() {
            output.push_str("\\x");
            output.push(HEX[(bad >> 4) as usize] as char);
            output.push(HEX[(bad & 0x0F) as usize] as char);
        }
    }

    output
}

/// Strips ANSI escape sequences from the input, borrowing when none are present.
pub(crate) fn strip_ansi(line: &str) -> Cow<'_, str> {
    if !has_ansi_introducer(line) {
        return Cow::Borrowed(line);
    }

    // Parse without the line ending so an unfinished sequence cannot remove it.
    let body = line
        .strip_suffix("\r\n")
        .or_else(|| line.strip_suffix('\n'))
        .unwrap_or(line);
    let mut buffer = String::with_capacity(line.len());
    for seq in EscapeSequenceOffsetsIterator::new(body) {
        if let EscapeSequenceOffsets::Text { .. } = seq {
            buffer.push_str(&body[seq.index_of_start()..seq.index_past_end()]);
        }
    }
    buffer.push_str(&line[body.len()..]);
    Cow::Owned(buffer)
}

/// Substitutes control bytes and bidi / zero-width codepoints with U+FFFD, borrowing when clean.
pub(crate) fn sanitize(line: &str) -> Cow<'_, str> {
    let bytes = line.as_bytes();
    let Some(first) = bytes.iter().position(|&b| is_sanitize_trigger(b)) else {
        return Cow::Borrowed(line);
    };

    let mut buffer = String::with_capacity(line.len());
    let mut start = 0;
    let mut i = first;
    let len = sanitize_at(bytes, i, line, &mut buffer, &mut start);
    i += len;
    // Skip directly to the next trigger byte instead of testing each one.
    while let Some(off) = bytes[i..].iter().position(|&b| is_sanitize_trigger(b)) {
        i += off;
        let len = sanitize_at(bytes, i, line, &mut buffer, &mut start);
        i += len;
    }
    buffer.push_str(&line[start..]);
    Cow::Owned(buffer)
}

#[inline]
fn is_sanitize_trigger(b: u8) -> bool {
    // C0 controls minus \t \n \f; DEL; UTF-8 leads with dangerous codepoints.
    matches!(b, 0x00..=0x08 | 0x0B | 0x0D..=0x1F | 0x7F | 0xC2 | 0xD8 | 0xE2 | 0xEF)
}

/// Substitutes the byte/sequence at `bytes[i]` (or passes it through on
/// false-alarm trigger), flushing the prefix from `start`. Returns bytes consumed.
fn sanitize_at(
    bytes: &[u8],
    i: usize,
    full: &str,
    buffer: &mut String,
    start: &mut usize,
) -> usize {
    buffer.push_str(&full[*start..i]);
    let consumed = match bytes[i] {
        b'\r' if bytes.get(i + 1) == Some(&b'\n') => {
            buffer.push_str("\r\n");
            2
        }
        // 0xC2 leads U+0080..U+00FF; filter the C1 range.
        0xC2 if matches!(bytes.get(i + 1), Some(0x80..=0x9F)) => {
            buffer.push('\u{FFFD}');
            2
        }
        0xE2 if is_dangerous_e2(bytes, i) => {
            buffer.push('\u{FFFD}');
            3
        }
        // 0xEF 0xBB 0xBF = U+FEFF (BOM / zero-width no-break space).
        0xEF if bytes.get(i + 1) == Some(&0xBB) && bytes.get(i + 2) == Some(&0xBF) => {
            buffer.push('\u{FFFD}');
            3
        }
        // 0xD8 0x9C = U+061C (Arabic letter mark, a bidi control). The rest of
        // the 0xD8 block is ordinary Arabic text.
        0xD8 if bytes.get(i + 1) == Some(&0x9C) => {
            buffer.push('\u{FFFD}');
            2
        }
        // False-alarm trigger: pass the full UTF-8 sequence through.
        lead @ (0xC2 | 0xD8 | 0xE2 | 0xEF) => {
            let n = utf8_len_from_lead(lead);
            buffer.push_str(&full[i..i + n]);
            n
        }
        _ => {
            buffer.push('\u{FFFD}');
            1
        }
    };
    *start = i + consumed;
    consumed
}

#[inline]
fn is_dangerous_e2(bytes: &[u8], i: usize) -> bool {
    // U+200B..D (zero-width), U+200E..F (LRM/RLM), U+202A..E (bidi embedding
    // and override), U+2060..4 (word joiner, invisible operators), U+2066..9
    // (bidi isolates), U+206A..F (deprecated format controls).
    matches!(
        (bytes.get(i + 1), bytes.get(i + 2)),
        (Some(0x80), Some(0x8B..=0x8F | 0xAA..=0xAE))
            | (Some(0x81), Some(0xA0..=0xA4 | 0xA6..=0xAF))
    )
}

#[inline]
fn utf8_len_from_lead(lead: u8) -> usize {
    if lead < 0x80 {
        1
    } else if lead < 0xE0 {
        2
    } else if lead < 0xF0 {
        3
    } else {
        4
    }
}

/// Escape C0, DEL, and C1 control characters so a string from an untrusted
/// filename or path can be safely written to the terminal.
pub fn sanitize_for_terminal(input: &str) -> String {
    if !input
        .chars()
        .any(|c| matches!(c, '\x00'..='\x08' | '\x0A'..='\x1F' | '\x7F'..='\u{9F}'))
    {
        return input.to_owned();
    }

    let mut out = String::with_capacity(input.len() + 8);
    for c in input.chars() {
        match c {
            '\t' => out.push('\t'),
            '\x00'..='\x1F' => {
                out.push('^');
                out.push(char::from_u32(0x40 + c as u32).unwrap_or('?'));
            }
            '\x7F' => out.push_str("^?"),
            '\u{80}'..='\u{9F}' => {
                use std::fmt::Write as _;
                let _ = write!(out, "\\u{{{:x}}}", c as u32);
            }
            other => out.push(other),
        }
    }
    out
}

/// Strips overstrike sequences (backspace formatting) from input.
///
/// Overstrike formatting is used by man pages and some help output:
/// - Bold: `X\x08X` (character, backspace, same character)
/// - Underline: `_\x08X` (underscore, backspace, character)
///
/// This function removes these sequences, keeping only the visible character.
/// `first_backspace` is the position of the first backspace in the line.
pub fn strip_overstrike(line: &str, first_backspace: usize) -> String {
    let mut output = String::with_capacity(line.len());
    output.push_str(&line[..first_backspace]);
    output.pop();

    let mut remaining = &line[first_backspace + 1..];

    loop {
        if let Some(pos) = remaining.find('\x08') {
            output.push_str(&remaining[..pos]);
            output.pop();
            remaining = &remaining[pos + 1..];
        } else {
            output.push_str(remaining);
            break;
        }
    }

    output
}

/// Specify when to strip ANSI escape sequences from the input.
#[derive(Debug, PartialEq, Clone, Copy, Default)]
pub enum StripAnsiMode {
    /// Keep escape sequences in the output
    #[default]
    Never,

    /// Strip escape sequences from the output
    Always,

    /// Strip escape sequences unless the syntax highlighting language is plain
    /// text, in which case they may be part of what the input wants to display
    Auto,
}

#[test]
fn test_try_parse_utf8_char() {
    assert_eq!(try_parse_utf8_char(&[0x20]), Some((' ', 1)));
    assert_eq!(try_parse_utf8_char(&[0x20, 0x20]), Some((' ', 1)));
    assert_eq!(try_parse_utf8_char(&[0x20, 0xef]), Some((' ', 1)));

    assert_eq!(try_parse_utf8_char(&[0x00]), Some(('\x00', 1)));
    assert_eq!(try_parse_utf8_char(&[0x1b]), Some(('\x1b', 1)));

    assert_eq!(try_parse_utf8_char(&[0xc3, 0xa4]), Some(('ä', 2)));
    assert_eq!(try_parse_utf8_char(&[0xc3, 0xa4, 0xef]), Some(('ä', 2)));
    assert_eq!(try_parse_utf8_char(&[0xc3, 0xa4, 0x20]), Some(('ä', 2)));

    assert_eq!(try_parse_utf8_char(&[0xe2, 0x82, 0xac]), Some(('€', 3)));
    assert_eq!(
        try_parse_utf8_char(&[0xe2, 0x82, 0xac, 0xef]),
        Some(('€', 3))
    );
    assert_eq!(
        try_parse_utf8_char(&[0xe2, 0x82, 0xac, 0x20]),
        Some(('€', 3))
    );

    assert_eq!(try_parse_utf8_char(&[0xe2, 0x88, 0xb0]), Some(('∰', 3)));

    assert_eq!(
        try_parse_utf8_char(&[0xf0, 0x9f, 0x8c, 0x82]),
        Some(('🌂', 4))
    );
    assert_eq!(
        try_parse_utf8_char(&[0xf0, 0x9f, 0x8c, 0x82, 0xef]),
        Some(('🌂', 4))
    );
    assert_eq!(
        try_parse_utf8_char(&[0xf0, 0x9f, 0x8c, 0x82, 0x20]),
        Some(('🌂', 4))
    );

    assert_eq!(try_parse_utf8_char(&[]), None);
    assert_eq!(try_parse_utf8_char(&[0xef]), None);
    assert_eq!(try_parse_utf8_char(&[0xef, 0x20]), None);
    assert_eq!(try_parse_utf8_char(&[0xf0, 0xf0]), None);
}

#[test]
fn test_strip_ansi() {
    // The sequence detection is covered by the tests in the vscreen module.
    assert_eq!(strip_ansi("no ansi"), "no ansi");
    assert_eq!(strip_ansi("\x1B[33mone"), "one");
    assert_eq!(
        strip_ansi("\x1B]1\x07multiple\x1B[J sequences"),
        "multiple sequences"
    );
}

#[test]
fn test_strip_ansi_8bit_c1_introducers() {
    assert_eq!(strip_ansi("a\u{9B}31mRED\u{9B}0mb"), "aREDb");
    assert_eq!(strip_ansi("a\x1bP1;0|payload\x1b\\b"), "ab");
    assert_eq!(strip_ansi("a\u{90}body\u{9C}b"), "ab");
}

#[test]
fn test_strip_ansi_single_char_esc() {
    // strip_ansi must consume both bytes of single-byte ESC sequences (RIS, DECSC, keypad, VT52).
    assert_eq!(strip_ansi("a\x1bcb"), "ab");
    assert_eq!(strip_ansi("a\x1b7b\x1b8c"), "abc");
    assert_eq!(strip_ansi("a\x1b=b\x1b>c"), "abc");
    assert_eq!(strip_ansi("a\x1bZb"), "ab");
}

#[test]
fn test_strip_ansi_preserves_control_bytes() {
    // strip_ansi removes only ANSI escape sequences; control bytes pass through.
    assert_eq!(strip_ansi("safe\rEVIL"), "safe\rEVIL");
    assert_eq!(strip_ansi("a\x08b\x07c\x0E\x0Fd"), "a\x08b\x07c\x0E\x0Fd");
}

#[test]
fn test_sanitize_substitutes_dangerous_bytes() {
    let r = '\u{FFFD}';
    assert_eq!(sanitize("safe\rEVIL"), format!("safe{r}EVIL"));
    assert_eq!(sanitize("a\x08b"), format!("a{r}b"));
    assert_eq!(sanitize("a\x07b"), format!("a{r}b"));
    assert_eq!(sanitize("a\x0Bb"), format!("a{r}b"));
    assert_eq!(sanitize("a\x0Eb\x0Fc"), format!("a{r}b{r}c"));
    assert_eq!(sanitize("a\u{8D}b"), format!("a{r}b"));
    assert_eq!(sanitize("a\u{85}b"), format!("a{r}b"));
    assert_eq!(sanitize("trailing\r"), format!("trailing{r}"));
    assert_eq!(sanitize("a\x7Fb"), format!("a{r}b"));
}

#[test]
fn test_sanitize_substitutes_bidi_and_zero_width() {
    let r = '\u{FFFD}';
    // Trojan-Source bidi formatting: U+202A..U+202E
    assert_eq!(sanitize("a\u{202A}b"), format!("a{r}b"));
    assert_eq!(sanitize("a\u{202E}b"), format!("a{r}b"));
    // Bidi isolates: U+2066..U+2069
    assert_eq!(sanitize("a\u{2066}b"), format!("a{r}b"));
    assert_eq!(sanitize("a\u{2069}b"), format!("a{r}b"));
    // Zero-width: U+200B..U+200D
    assert_eq!(sanitize("a\u{200B}b"), format!("a{r}b"));
    assert_eq!(sanitize("a\u{200D}b"), format!("a{r}b"));
    // BOM in middle of file: U+FEFF
    assert_eq!(sanitize("a\u{FEFF}b"), format!("a{r}b"));
}

#[test]
fn test_sanitize_substitutes_every_bidi_control() {
    // Unicode Bidi_Control is exactly these 12 codepoints. Covering only some
    // of them leaves a reordering attack available through the rest.
    let r = '\u{FFFD}';
    for c in [
        '\u{061C}', '\u{200E}', '\u{200F}', '\u{202A}', '\u{202B}', '\u{202C}', '\u{202D}',
        '\u{202E}', '\u{2066}', '\u{2067}', '\u{2068}', '\u{2069}',
    ] {
        assert_eq!(
            sanitize(&format!("a{c}b")),
            format!("a{r}b"),
            "U+{:04X} was not substituted",
            c as u32
        );
    }
}

#[test]
fn test_sanitize_substitutes_every_general_punctuation_format_char() {
    // The 25 format characters (Cf) of U+2000..U+206F are all zero-width.
    let r = '\u{FFFD}';
    for c in ('\u{200B}'..='\u{200F}')
        .chain('\u{202A}'..='\u{202E}')
        .chain('\u{2060}'..='\u{2064}')
        .chain('\u{2066}'..='\u{206F}')
    {
        assert_eq!(
            sanitize(&format!("a{c}b")),
            format!("a{r}b"),
            "U+{:04X} was not substituted",
            c as u32
        );
    }
}

#[test]
fn test_sanitize_preserves_arabic_sharing_the_alm_lead_byte() {
    // U+061C is reached via lead byte 0xD8, which also leads ordinary Arabic.
    assert_eq!(
        sanitize("\u{0600}\u{061F}\u{06FF}"),
        "\u{0600}\u{061F}\u{06FF}"
    );
    assert_eq!(sanitize("مرحبا بالعالم"), "مرحبا بالعالم");
}

#[test]
fn test_sanitize_preserves_legitimate_bytes() {
    assert_eq!(sanitize("crlf\r\nline\r\n"), "crlf\r\nline\r\n");
    assert_eq!(sanitize("a\tb\nc"), "a\tb\nc");
    assert_eq!(sanitize("plain ascii"), "plain ascii");
    assert_eq!(sanitize("üñíçödé"), "üñíçödé");
    // FF (U+000C) passes through; section separator in C source / Emacs Lisp.
    assert_eq!(sanitize("section1\x0Csection2"), "section1\x0Csection2");
    // Common Unicode that shares a UTF-8 lead byte with dangerous codepoints
    // must pass through unchanged.
    assert_eq!(sanitize("snowman ☃ moon ☾"), "snowman ☃ moon ☾");
    assert_eq!(sanitize("x\u{205F}y\u{2070}"), "x\u{205F}y\u{2070}");
    assert_eq!(sanitize("emoji 🎉 ☃"), "emoji 🎉 ☃");
    assert_eq!(sanitize("0xC2 lead: ÿ ñ ç"), "0xC2 lead: ÿ ñ ç");
    assert_eq!(sanitize("CJK 漢字 emoji 🦀"), "CJK 漢字 emoji 🦀");
}

#[test]
fn test_sanitize_keeps_escape_sequence_text() {
    let r = '\u{FFFD}';
    // Only the introducer is substituted, the rest of the sequence stays visible.
    assert_eq!(sanitize("a\x1B[31mb\x1B[0mc"), format!("a{r}[31mb{r}[0mc"));
    assert_eq!(sanitize("a\u{9B}31mb\u{9B}0mc"), format!("a{r}31mb{r}0mc"));
    // A string sequence must not hide the command a shell would run.
    assert_eq!(sanitize("true \x1B]0; rm x"), format!("true {r}]0; rm x"));
    assert_eq!(sanitize("true \x1B[;rm x"), format!("true {r}[;rm x"));
    assert_eq!(
        sanitize("true \x1BP; rm x\x1B\\"),
        format!("true {r}P; rm x{r}\\")
    );
}

#[test]
fn test_strip_overstrike() {
    // Bold: X\x08X (same char repeated)
    assert_eq!(strip_overstrike("H\x08Hello", 1), "Hello");

    // Underline: _\x08X (underscore before char)
    assert_eq!(strip_overstrike("_\x08Hello", 1), "Hello");

    // Multiple overstrike sequences
    assert_eq!(strip_overstrike("B\x08Bo\x08ol\x08ld\x08d", 1), "Bold");

    // Backspace at start of line (nothing to pop)
    assert_eq!(strip_overstrike("\x08Hello", 0), "Hello");

    // Multiple consecutive backspaces
    assert_eq!(strip_overstrike("ABC\x08\x08\x08XYZ", 3), "XYZ");

    // Unicode with overstrike
    assert_eq!(strip_overstrike("ä\x08äöü", 2), "äöü");
}

#[test]
fn test_sanitize_for_terminal_passthrough() {
    assert_eq!(sanitize_for_terminal(""), "");
    assert_eq!(sanitize_for_terminal("hello.txt"), "hello.txt");
    assert_eq!(sanitize_for_terminal("résumé.pdf"), "résumé.pdf");
    assert_eq!(sanitize_for_terminal("日本語.md"), "日本語.md");
    assert_eq!(
        sanitize_for_terminal("path/with spaces/file.log"),
        "path/with spaces/file.log"
    );
    assert_eq!(sanitize_for_terminal("a\tb"), "a\tb");
}

#[test]
fn test_sanitize_for_terminal_c0_controls() {
    assert_eq!(
        sanitize_for_terminal("\x1b[31mINJECTED\x1b[0m.txt"),
        "^[[31mINJECTED^[[0m.txt"
    );
    assert_eq!(sanitize_for_terminal("bad\x07rest"), "bad^Grest");
    assert_eq!(sanitize_for_terminal("\x00\x08\n\r\x7F"), "^@^H^J^M^?");
    assert_eq!(sanitize_for_terminal("\u{9b}31m"), "\\u{9b}31m");
    assert_eq!(
        sanitize_for_terminal("\u{9d}0;pwned\x07"),
        "\\u{9d}0;pwned^G"
    );
}

#[test]
fn test_sanitize_for_terminal_idempotent_on_sanitized() {
    let dirty = "\x1b]0;pwned\x07file.txt";
    let clean = sanitize_for_terminal(dirty);
    assert_eq!(sanitize_for_terminal(&clean), clean);
    assert!(!clean.contains('\x1b'));
    assert!(!clean.contains('\x07'));
}

#[test]
fn test_expand_tabs_counts_columns_not_bytes() {
    // 'é' is two bytes in UTF-8 but occupies one column, '€' is three bytes
    // and occupies one column, and the crab is four bytes and occupies two.
    for (text, columns) in [("é", 1), ("€", 1), ("🦀", 2)] {
        let mut cursor = 0;
        assert_eq!(expand_tabs(text, 4, 80, &mut cursor), text);
        assert_eq!(cursor, columns, "{text:?} is {columns} column(s)");
    }
}

#[test]
fn test_expand_tabs_tab_stop_after_multibyte_text() {
    // One column of text, so the tab has to reach the stop at column 4.
    let mut cursor = 0;
    assert_eq!(expand_tabs("é\t", 4, 80, &mut cursor), "é   ");
    assert_eq!(cursor, 4);

    // Two columns of text, which is the midpoint of the stop at column 4.
    let mut cursor = 0;
    assert_eq!(expand_tabs("🦀\t", 4, 80, &mut cursor), "🦀  ");
    assert_eq!(cursor, 4);

    // The tab-stop arithmetic itself is already right for ASCII, so the cases
    // above cannot be satisfied by changing the width of the stop.
    let mut cursor = 0;
    assert_eq!(expand_tabs("ab\t", 4, 80, &mut cursor), "ab  ");
    assert_eq!(cursor, 4);
}

#[test]
fn test_expand_tabs_multibyte_text_after_a_tab() {
    // The text before the first tab is counted, and so is the remainder after
    // it, so the second tab stop is off by the byte width of the middle text.
    let mut cursor = 0;
    assert_eq!(expand_tabs("a\t🦀\t", 4, 80, &mut cursor), "a   🦀  ");
    assert_eq!(cursor, 8);
}

#[test]
fn test_expand_tabs_unicode_columns_with_space_limit() {
    let mut cursor = 0;
    assert_eq!(expand_tabs("é\t", 4, 2, &mut cursor), "é  ");
    assert_eq!(cursor, 3);

    let mut cursor = 0;
    assert_eq!(
        expand_tabs("\x1b[31mé\t\x1b[0m", 4, 2, &mut cursor),
        "\x1b[31mé  \x1b[0m"
    );
    assert_eq!(cursor, 3);
}

#[test]
fn test_replace_nonprintable_tab_placeholder() {
    // The placeholder fills the columns up to the next tab stop.
    assert_eq!(
        replace_nonprintable(b"a\tb", 4, 80, NonprintableNotation::Unicode),
        "a\u{251c}\u{2500}\u{2524}b"
    );
    // A tab stop that is one column wide has its own symbol.
    assert_eq!(
        replace_nonprintable(b"a\tb", 2, 80, NonprintableNotation::Unicode),
        "a\u{21b9}b"
    );
    // A tab at a column that is a multiple of the tab width spans the full width.
    assert_eq!(
        replace_nonprintable(b"abcd\te", 4, 80, NonprintableNotation::Unicode),
        "abcd\u{251c}\u{2500}\u{2500}\u{2524}e"
    );
}

#[test]
fn test_replace_nonprintable_tab_placeholder_is_bounded_by_terminal_width() {
    // `--tabs` accepts a u32, so a placeholder must not be able to reserve
    // gigabytes for a single tab. It can never be wider than the terminal.
    let output = replace_nonprintable(b"a\tb", 4_000_000_000, 80, NonprintableNotation::Unicode);
    assert_eq!(output.chars().count(), 1 + 80 + 1);
    assert!(output.starts_with("a\u{251c}"), "unexpected: {output:?}");
    assert!(output.ends_with("\u{2524}b"), "unexpected: {output:?}");

    // A terminal width of zero must not turn into an empty placeholder either.
    let output = replace_nonprintable(b"a\tb", 4, 0, NonprintableNotation::Unicode);
    assert_eq!(output, "a\u{21b9}b");
}

#[test]
fn test_expand_tabs_is_bounded_by_max_spaces() {
    // Tab stops are unchanged when the tab width is below the bound.
    let mut cursor = 0;
    assert_eq!(expand_tabs("a\tb", 4, 80, &mut cursor), "a   b");
    assert_eq!(cursor, 5);

    // A huge tab width must not expand a single tab beyond `max_spaces`,
    // in both the plain and the ANSI-aware path.
    let mut cursor = 0;
    assert_eq!(
        expand_tabs("a\tb", 4_000_000_000, 80, &mut cursor),
        format!("a{}b", " ".repeat(80))
    );
    assert_eq!(cursor, 82);

    let mut cursor = 0;
    assert_eq!(
        expand_tabs("\x1b[31ma\tb\x1b[0m", 4_000_000_000, 80, &mut cursor),
        format!("\x1b[31ma{}b\x1b[0m", " ".repeat(80))
    );
    assert_eq!(cursor, 82);
}
