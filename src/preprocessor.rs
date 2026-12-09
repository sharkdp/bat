use std::borrow::Cow;

use crate::{
    nonprintable_notation::NonprintableNotation,
    vscreen::{
        has_ansi_introducer, AnsiStyle, EscapeSequence, EscapeSequenceIterator,
        EscapeSequenceOffsets, EscapeSequenceOffsetsIterator,
    },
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

/// Expand tabs like an ANSI-enabled expand(1).
pub(crate) fn expand_tabs<'a>(line: &'a str, width: usize, cursor: &mut usize) -> Cow<'a, str> {
    if !has_ansi_introducer(line) {
        if !line.as_bytes().contains(&b'\t') {
            *cursor += line.len();
            return Cow::Borrowed(line);
        }

        let mut buffer = String::with_capacity(line.len() + 16);
        let mut rest = line;
        while let Some(index) = rest.find('\t') {
            if index > 0 {
                *cursor += index;
                buffer.push_str(&rest[..index]);
            }
            let spaces = width - (*cursor % width);
            *cursor += spaces;
            push_repeated_spaces(&mut buffer, spaces);
            rest = &rest[index + 1..];
        }
        *cursor += rest.len();
        buffer.push_str(rest);
        return Cow::Owned(buffer);
    }

    let mut buffer = String::with_capacity(line.len() * 2);

    for seq in EscapeSequenceOffsetsIterator::new(line) {
        match seq {
            EscapeSequenceOffsets::Text { .. } => {
                let mut text = &line[seq.index_of_start()..seq.index_past_end()];
                while let Some(index) = text.find('\t') {
                    // Add previous text.
                    if index > 0 {
                        *cursor += index;
                        buffer.push_str(&text[0..index]);
                    }

                    // Add tab.
                    let spaces = width - (*cursor % width);
                    *cursor += spaces;
                    push_repeated_spaces(&mut buffer, spaces);

                    // Next.
                    text = &text[index + 1..text.len()];
                }

                *cursor += text.len();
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
    nonprintable_notation: NonprintableNotation,
) -> String {
    const HEX: &[u8; 16] = b"0123456789ABCDEF";
    let mut output = String::with_capacity(input.len() + input.len() / 8);

    let tab_width = if tab_width == 0 { 4 } else { tab_width };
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
                        let tab_stop = tab_width - ((line_idx - 1) % tab_width);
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
    // and override), U+2066..9 (bidi isolates).
    matches!(
        (bytes.get(i + 1), bytes.get(i + 2)),
        (Some(0x80), Some(0x8B..=0x8F | 0xAA..=0xAE)) | (Some(0x81), Some(0xA6..=0xA9))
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

/// Strip ANSI escape sequences from a line, returning both the stripped text
/// and a style overlay that maps byte positions in the stripped text to the
/// `AnsiStyle` that was active at each position in the original text.
///
/// This allows syntax highlighting (syntect) to operate on clean text, while
/// preserving the original ANSI formatting (bold, underline, color, etc.) for
/// re-application during rendering.
///
/// `current_style` is the style in effect where the line starts, and is left as
/// the style in effect where it ends, so formatting can span lines.
pub fn strip_ansi_with_overlay(
    line: &str,
    current_style: &mut AnsiStyle,
) -> (String, Vec<(usize, AnsiStyle)>) {
    let mut stripped = String::with_capacity(line.len());
    let mut style_changes: Vec<(usize, AnsiStyle)> = Vec::new();

    for chunk in EscapeSequenceIterator::new(line) {
        match chunk {
            EscapeSequence::Text(text) => {
                let offset = stripped.len();

                // Only record a style change if it differs from the last recorded one.
                let is_style_change = style_changes
                    .last()
                    .is_none_or(|(_, prev)| prev != current_style);

                if is_style_change {
                    style_changes.push((offset, current_style.clone()));
                }

                stripped.push_str(text);
            }
            // Only SGR and OSC 8 hyperlinks are re-applied. Other sequences, such as
            // cursor, erase and charset controls, are dropped as plain stripping
            // drops them: AnsiStyle would keep them in a buffer that every
            // recorded style copies, but never shows.
            EscapeSequence::CSI {
                final_byte: "m", ..
            } => {
                current_style.update(chunk);
            }
            EscapeSequence::OSC { command, .. } if command.starts_with("8;") => {
                current_style.update(chunk);
            }
            _ => {}
        }
    }

    (stripped, style_changes)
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
    if !has_ansi_introducer(line) {
        // Without escape sequences, the character before a backspace is simply
        // the last one in the output.
        let mut output = String::with_capacity(line.len());
        output.push_str(&line[..first_backspace]);
        output.pop();

        let mut remaining = &line[first_backspace + 1..];
        while let Some(pos) = remaining.find('\x08') {
            output.push_str(&remaining[..pos]);
            output.pop();
            remaining = &remaining[pos + 1..];
        }
        output.push_str(remaining);
        return output;
    }

    // With escape sequences, a backspace removes the last visible character
    // before it, not the end of an escape sequence. One pass records what to
    // drop, keeping a stack of the visible characters still kept.
    let mut dropped = vec![false; line.len()];
    let mut visible: Vec<(usize, usize)> = Vec::new();
    for seq in EscapeSequenceOffsetsIterator::new(line) {
        if let EscapeSequenceOffsets::Text { .. } = seq {
            let start = seq.index_of_start();
            for (offset, chr) in line[start..seq.index_past_end()].char_indices() {
                let at = start + offset;
                if chr == '\x08' {
                    dropped[at] = true;
                    if let Some((char_start, char_end)) = visible.pop() {
                        dropped[char_start..char_end].fill(true);
                    }
                } else {
                    visible.push((at, at + chr.len_utf8()));
                }
            }
        }
    }

    // Dropped ranges are whole characters, so every kept run is valid UTF-8.
    let mut output = String::with_capacity(line.len());
    let mut kept_from = None;
    for (at, &drop) in dropped.iter().enumerate() {
        match (drop, kept_from) {
            (false, None) => kept_from = Some(at),
            (true, Some(from)) => {
                output.push_str(&line[from..at]);
                kept_from = None;
            }
            _ => {}
        }
    }
    if let Some(from) = kept_from {
        output.push_str(&line[from..]);
    }
    output
}

/// Controls when ANSI escape sequences are stripped from input before rendering.
///
/// - `Never` (default): escape sequences pass through to the terminal unchanged.
/// - `Always`: all escape sequences are stripped and discarded.
/// - `Auto`: plain text keeps its escape sequences. For any other syntax they are
///   stripped before highlighting, and the input's own formatting (bold, underline,
///   OSC 8 hyperlinks) is re-applied to the output, so both survive. Recommended for
///   use as MANPAGER (e.g. `MANPAGER="bat -pl man --strip-ansi=auto"`).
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
fn test_strip_overstrike_preserves_ansi_before_backspace() {
    assert_eq!(strip_overstrike("v\x1b[22m\x08v", 6), "\x1b[22mv");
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

// ── strip_ansi_with_overlay tests ──────────────────────────────────────────

/// Helper: extract the AnsiStyle at a given byte offset
/// within the stripped text, using the same binary-search logic as the printer.
#[cfg(test)]
fn overlay_style_at(offset: usize, overlay: &[(usize, AnsiStyle)]) -> AnsiStyle {
    match overlay.binary_search_by_key(&offset, |(pos, _)| *pos) {
        Ok(idx) => overlay[idx].1.clone(),
        Err(idx) => {
            if idx == 0 {
                AnsiStyle::new()
            } else {
                overlay[idx - 1].1.clone()
            }
        }
    }
}

#[test]
fn test_strip_ansi_with_overlay_no_ansi() {
    let (stripped, overlay) = strip_ansi_with_overlay("plain text", &mut AnsiStyle::new());
    assert_eq!(stripped, "plain text");
    // Default style at offset 0 produces empty display (no ANSI codes)
    assert_eq!(
        format!("{}", overlay_style_at(0, &overlay)),
        "",
        "default style should produce no ANSI output"
    );
}

#[test]
fn test_strip_ansi_with_overlay_bold_on_off() {
    let (stripped, overlay) =
        strip_ansi_with_overlay("\x1B[1mNAME\x1B[22m more", &mut AnsiStyle::new());
    assert_eq!(stripped, "NAME more");

    let style = overlay_style_at(0, &overlay);
    assert!(
        format!("{style}").contains("\x1B[1m"),
        "bold should be active at offset 0"
    );

    // After "NAME " at offset 5, bold should be off due to \x1B[22m
    let style_after = overlay_style_at(5, &overlay);
    assert!(
        !format!("{style_after}").contains("\x1B[1m"),
        "bold should be off after \\x1B[22m"
    );
}

#[test]
fn test_strip_ansi_with_overlay_underline_on_off() {
    let (stripped, overlay) =
        strip_ansi_with_overlay("\x1B[4marg\x1B[24m rest", &mut AnsiStyle::new());
    assert_eq!(stripped, "arg rest");

    let style = overlay_style_at(0, &overlay);
    assert!(
        format!("{style}").contains("\x1B[4m"),
        "underline should be active"
    );

    let style_after = overlay_style_at(3, &overlay);
    assert!(
        !format!("{style_after}").contains("\x1B[4m"),
        "underline should be off after \\x1B[24m"
    );
}

#[test]
fn test_strip_ansi_with_overlay_bold_and_underline_combined() {
    let input = "\x1B[1mNAME\x1B[22m\x1B[4muname\x1B[24m";
    let (stripped, overlay) = strip_ansi_with_overlay(input, &mut AnsiStyle::new());
    assert_eq!(stripped, "NAMEuname");

    let style_name = overlay_style_at(0, &overlay);
    let name_fmt = format!("{style_name}");
    assert!(name_fmt.contains("\x1B[1m"), "bold active for NAME");
    assert!(!name_fmt.contains("\x1B[4m"), "underline off for NAME");

    let style_arg = overlay_style_at(4, &overlay);
    let arg_fmt = format!("{style_arg}");
    assert!(!arg_fmt.contains("\x1B[1m"), "bold off for uname");
    assert!(arg_fmt.contains("\x1B[4m"), "underline active for uname");
}

#[test]
fn test_strip_ansi_with_overlay_dim() {
    let (stripped, overlay) =
        strip_ansi_with_overlay("\x1B[2mdim text\x1B[22m", &mut AnsiStyle::new());
    assert_eq!(stripped, "dim text");

    let style = overlay_style_at(0, &overlay);
    assert!(
        format!("{style}").contains("\x1B[2m"),
        "dim should be active"
    );
}

#[test]
fn test_strip_ansi_with_overlay_italic() {
    let (stripped, overlay) =
        strip_ansi_with_overlay("\x1B[3mitalic\x1B[23m rest", &mut AnsiStyle::new());
    assert_eq!(stripped, "italic rest");

    let style = overlay_style_at(0, &overlay);
    assert!(
        format!("{style}").contains("\x1B[3m"),
        "italic should be active"
    );

    let style_after = overlay_style_at(6, &overlay);
    assert!(
        !format!("{style_after}").contains("\x1B[3m"),
        "italic should be off after \\x1B[23m"
    );
}

#[test]
fn test_strip_ansi_with_overlay_foreground_color() {
    let (stripped, overlay) =
        strip_ansi_with_overlay("\x1B[33mColor\x1B[39m", &mut AnsiStyle::new());
    assert_eq!(stripped, "Color");

    let style = overlay_style_at(0, &overlay);
    assert!(
        format!("{style}").contains("\x1B[33m"),
        "foreground color should be active"
    );
}

#[test]
fn test_strip_ansi_with_overlay_256_color() {
    let (stripped, overlay) =
        strip_ansi_with_overlay("\x1B[38;5;182mHeading\x1B[39m", &mut AnsiStyle::new());
    assert_eq!(stripped, "Heading");

    let style = overlay_style_at(0, &overlay);
    assert!(
        format!("{style}").contains("38;5;182"),
        "foreground should contain 256-color code 182"
    );
}

#[test]
fn test_strip_ansi_with_overlay_truecolor() {
    let (stripped, overlay) =
        strip_ansi_with_overlay("\x1B[38;2;255;100;0mOrange\x1B[39m", &mut AnsiStyle::new());
    assert_eq!(stripped, "Orange");

    let style = overlay_style_at(0, &overlay);
    assert!(
        format!("{style}").contains("38;2;255;100;0"),
        "foreground should contain truecolor code"
    );
}

#[test]
fn test_strip_ansi_with_overlay_background_color() {
    let (stripped, overlay) = strip_ansi_with_overlay("\x1B[41mBG\x1B[49m", &mut AnsiStyle::new());
    assert_eq!(stripped, "BG");

    let style = overlay_style_at(0, &overlay);
    assert!(
        format!("{style}").contains("\x1B[41m"),
        "background color should be active"
    );
}

#[test]
fn test_strip_ansi_with_overlay_sgr_reset() {
    let (stripped, overlay) =
        strip_ansi_with_overlay("\x1B[1;33mBoldYellow\x1B[0mplain", &mut AnsiStyle::new());
    assert_eq!(stripped, "BoldYellowplain");

    let style_bold = overlay_style_at(0, &overlay);
    let bold_fmt = format!("{style_bold}");
    assert!(bold_fmt.contains("\x1B[1m"), "bold active before reset");
    assert!(
        bold_fmt.contains("\x1B[33m"),
        "foreground active before reset"
    );

    let style_plain = overlay_style_at(10, &overlay);
    let plain_fmt = format!("{style_plain}");
    assert!(!plain_fmt.contains("\x1B[1m"), "bold off after reset");
    assert!(
        !plain_fmt.contains("\x1B[33m"),
        "foreground off after reset"
    );
}

#[test]
fn test_strip_ansi_with_overlay_osc8_hyperlink() {
    let input = "\x1B]8;;man:sshd(8)\x1B\\sshd\x1B]8;;\x1B\\";
    let (stripped, overlay) = strip_ansi_with_overlay(input, &mut AnsiStyle::new());
    assert_eq!(stripped, "sshd");

    let style = overlay_style_at(0, &overlay);
    let fmt = format!("{style}");
    assert!(
        fmt.contains("\x1B]8;;"),
        "hyperlink should be active for linked text"
    );
    assert!(
        fmt.contains("man:sshd(8)"),
        "hyperlink URI should be preserved"
    );
    // Reset sequence should close the hyperlink
    assert_eq!(
        style.to_reset_sequence(),
        "\x1B]8;;\x1B\\",
        "reset should close hyperlink"
    );
}

#[test]
fn test_strip_ansi_with_overlay_osc8_hyperlink_open_close() {
    let input = "before\x1B]8;;https://example.com\x1B\\linked\x1B]8;;\x1B\\after";
    let (stripped, overlay) = strip_ansi_with_overlay(input, &mut AnsiStyle::new());
    assert_eq!(stripped, "beforelinkedafter");

    // "before" at offset 0: no hyperlink
    let style_before = overlay_style_at(0, &overlay);
    assert!(
        !format!("{style_before}").contains("\x1B]8;;"),
        "no hyperlink before opening"
    );

    // "linked" at offset 6: hyperlink open (has a URI)
    let style_linked = overlay_style_at(6, &overlay);
    let linked_fmt = format!("{style_linked}");
    assert!(
        linked_fmt.contains("\x1B]8;;"),
        "hyperlink present for linked text"
    );
    assert!(
        linked_fmt.contains("https://example.com"),
        "hyperlink URI in linked text"
    );

    // "after" at offset 12: hyperlink closed
    // NOTE: The current AnsiStyle implementation stores close sequences as
    // "\x1B]8;;\x1B\\" in the hyperlink field instead of clearing it.
    // This is a pre-existing limitation — the close sequence is present
    // but it's a no-op close rather than an open with a URI.
    let style_after = overlay_style_at(12, &overlay);
    let after_fmt = format!("{style_after}");
    assert!(
        !after_fmt.contains("https://example.com"),
        "hyperlink URI should be gone after close"
    );
    // The close hyperlink still produces output (a close escape sequence).
    // In an ideal fix, to_reset_sequence() would be empty for closed links.
}

#[test]
fn test_strip_ansi_with_overlay_man_page_heading() {
    let input = "\x1B[1mNAME\x1B[22m     uname - print system information";
    let (stripped, overlay) = strip_ansi_with_overlay(input, &mut AnsiStyle::new());
    assert_eq!(stripped, "NAME     uname - print system information");

    let style_name = overlay_style_at(0, &overlay);
    assert!(
        format!("{style_name}").contains("\x1B[1m"),
        "bold active for heading"
    );

    let style_body = overlay_style_at(4, &overlay);
    assert!(
        !format!("{style_body}").contains("\x1B[1m"),
        "bold off for body text"
    );
}

#[test]
fn test_strip_ansi_with_overlay_mixed_ansi_and_text() {
    let input = "plain\x1B[1mbold\x1B[22m\x1B[4muline\x1B[24mend";
    let (stripped, overlay) = strip_ansi_with_overlay(input, &mut AnsiStyle::new());
    assert_eq!(stripped, "plainboldulineend");

    let s0 = format!("{}", overlay_style_at(0, &overlay));
    assert!(!s0.contains("\x1B[1m") && !s0.contains("\x1B[4m"));

    let s5 = format!("{}", overlay_style_at(5, &overlay));
    assert!(s5.contains("\x1B[1m") && !s5.contains("\x1B[4m"));

    let s9 = format!("{}", overlay_style_at(9, &overlay));
    assert!(!s9.contains("\x1B[1m") && s9.contains("\x1B[4m"));

    let s14 = format!("{}", overlay_style_at(14, &overlay));
    assert!(!s14.contains("\x1B[1m") && !s14.contains("\x1B[4m"));
}

#[test]
fn test_strip_ansi_with_overlay_bold_reset_vs_specific() {
    // \x1B[22m resets BOTH bold and dim; \x1B[1m should not restore dim
    let input = "\x1B[1;2mbold+dim\x1B[22m\x1B[1monly-bold";
    let (stripped, overlay) = strip_ansi_with_overlay(input, &mut AnsiStyle::new());
    assert_eq!(stripped, "bold+dimonly-bold");

    let s0 = format!("{}", overlay_style_at(0, &overlay));
    assert!(s0.contains("\x1B[1m"), "bold should be active");
    assert!(s0.contains("\x1B[2m"), "dim should be active");

    let s9 = format!("{}", overlay_style_at(9, &overlay));
    assert!(s9.contains("\x1B[1m"), "bold active after re-enable");
    assert!(!s9.contains("\x1B[2m"), "dim off after 22m reset");
}

#[test]
fn test_strip_ansi_with_overlay_adjacent_style_changes() {
    // Style changes with no text between them should produce a single overlay
    // entry for the final style state
    let input = "\x1B[1m\x1B[33mcolored\x1B[0m";
    let (stripped, overlay) = strip_ansi_with_overlay(input, &mut AnsiStyle::new());
    assert_eq!(stripped, "colored");

    let style = overlay_style_at(0, &overlay);
    let fmt = format!("{style}");
    assert!(fmt.contains("\x1B[1m"), "bold active");
    assert!(fmt.contains("\x1B[33m"), "foreground active");
}

#[test]
fn test_strip_ansi_with_overlay_empty_input() {
    let (stripped, overlay) = strip_ansi_with_overlay("", &mut AnsiStyle::new());
    assert_eq!(stripped, "");
    assert!(overlay.is_empty());
}

#[test]
fn test_strip_ansi_with_overlay_only_escapes() {
    let (stripped, overlay) =
        strip_ansi_with_overlay("\x1B[1m\x1B[33m\x1B[0m", &mut AnsiStyle::new());
    assert_eq!(stripped, "");
    assert!(overlay.is_empty(), "no text means no overlay entries");
}

#[test]
fn test_strip_ansi_with_overlay_bold_with_osc8_combined() {
    // Bold heading containing a cross-reference hyperlink
    let input = "\x1B[1mSEE ALSO\x1B[22m  \x1B]8;;man:sshd(8)\x1B\\sshd(8)\x1B]8;;\x1B\\";
    let (stripped, overlay) = strip_ansi_with_overlay(input, &mut AnsiStyle::new());
    assert_eq!(stripped, "SEE ALSO  sshd(8)");

    let style_heading = overlay_style_at(0, &overlay);
    let heading_fmt = format!("{style_heading}");
    assert!(heading_fmt.contains("\x1B[1m"), "bold active for heading");
    assert!(!heading_fmt.contains("\x1B]8;;"), "no hyperlink in heading");

    let style_link = overlay_style_at(10, &overlay);
    let link_fmt = format!("{style_link}");
    assert!(!link_fmt.contains("\x1B[1m"), "no bold in link text");
    assert!(
        link_fmt.contains("\x1B]8;;"),
        "hyperlink active for link text"
    );
    assert!(link_fmt.contains("man:sshd(8)"), "hyperlink URI present");
}

#[test]
fn test_strip_ansi_with_overlay_ignores_controls_that_are_not_formatting() {
    // Erase-line and charset controls are dropped, as plain stripping drops
    // them. They must not record a style, or every text chunk would copy them.
    let input = "\x1B[Kx".repeat(1000) + "\x1B(0q\x1B(B";
    let (stripped, overlay) = strip_ansi_with_overlay(&input, &mut AnsiStyle::new());
    assert_eq!(stripped, "x".repeat(1000) + "q");
    assert_eq!(overlay.len(), 1, "only the start of the text has a style");
    assert!(overlay[0].1.is_empty());
}

#[test]
fn test_strip_ansi_with_overlay_carries_style_across_lines() {
    let mut style = AnsiStyle::new();
    let (_, overlay) = strip_ansi_with_overlay("\x1B[1mfirst\n", &mut style);
    assert!(format!("{}", overlay_style_at(0, &overlay)).contains("\x1B[1m"));

    let (_, overlay) = strip_ansi_with_overlay("second\x1B[22m end\n", &mut style);
    assert!(
        format!("{}", overlay_style_at(0, &overlay)).contains("\x1B[1m"),
        "bold continues on the next line"
    );
    assert!(!format!("{}", overlay_style_at(6, &overlay)).contains("\x1B[1m"));

    // A line with only escape sequences still changes the style.
    let (stripped, overlay) =
        strip_ansi_with_overlay("\x1B]8;;https://example.com\x1B\\", &mut style);
    assert_eq!(stripped, "");
    assert!(overlay.is_empty());
    let (_, overlay) = strip_ansi_with_overlay("linked\n", &mut style);
    assert!(format!("{}", overlay_style_at(0, &overlay)).contains("https://example.com"));
}

/// `strip_overstrike` as it was before it became linear: each backspace scans
/// the whole output again for its last visible character. The oracle for the
/// test below.
#[cfg(test)]
fn strip_overstrike_by_rescanning(line: &str, first_backspace: usize) -> String {
    fn pop_visible_char(output: &mut String) {
        let mut char_to_remove = None;
        for seq in EscapeSequenceOffsetsIterator::new(output) {
            if let EscapeSequenceOffsets::Text { .. } = seq {
                let start = seq.index_of_start();
                let text = &output[start..seq.index_past_end()];
                if let Some((relative_start, chr)) = text.char_indices().next_back() {
                    let char_start = start + relative_start;
                    char_to_remove = Some((char_start, char_start + chr.len_utf8()));
                }
            }
        }
        if let Some((start, end)) = char_to_remove {
            output.replace_range(start..end, "");
        }
    }

    let mut output = String::with_capacity(line.len());
    output.push_str(&line[..first_backspace]);
    pop_visible_char(&mut output);

    let mut remaining = &line[first_backspace + 1..];
    while let Some(pos) = remaining.find('\x08') {
        output.push_str(&remaining[..pos]);
        pop_visible_char(&mut output);
        remaining = &remaining[pos + 1..];
    }
    output.push_str(remaining);
    output
}

#[test]
fn test_strip_overstrike_matches_rescanning_on_every_short_input() {
    let tokens = ["a", "ä", "\x08", "\x1B[1m", "\x1B]8;;u\x1B\\"];
    let mut checked = 0;
    for length in 1..=6u32 {
        for mut n in 0..tokens.len().pow(length) {
            let mut line = String::new();
            for _ in 0..length {
                line.push_str(tokens[n % tokens.len()]);
                n /= tokens.len();
            }
            if let Some(first_backspace) = line.find('\x08') {
                assert_eq!(
                    strip_overstrike(&line, first_backspace),
                    strip_overstrike_by_rescanning(&line, first_backspace),
                    "{line:?}"
                );
                checked += 1;
            }
        }
    }
    assert!(checked > 10_000, "{checked}");
}
