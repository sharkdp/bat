use std::{
    fmt::{Display, Formatter},
    iter::Peekable,
    str::CharIndices,
};

// Wrapper to avoid unnecessary branching when input doesn't have ANSI escape sequences.
pub struct AnsiStyle {
    attributes: Option<Attributes>,
}

impl AnsiStyle {
    pub fn new() -> Self {
        AnsiStyle { attributes: None }
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.attributes.as_ref().is_none_or(Attributes::is_empty)
    }

    pub fn update(&mut self, sequence: EscapeSequence) -> bool {
        match &mut self.attributes {
            Some(a) => a.update(sequence),
            None => {
                self.attributes = Some(Attributes::new());
                self.attributes.as_mut().unwrap().update(sequence)
            }
        }
    }

    pub fn to_reset_sequence(&self) -> &'static str {
        match self.attributes {
            Some(ref a) => a.to_reset_sequence(),
            None => "",
        }
    }
}

impl Display for AnsiStyle {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self.attributes {
            Some(ref a) => a.fmt(f),
            None => Ok(()),
        }
    }
}

const SGR_BOLD: u16 = 1 << 0;
const SGR_DIM: u16 = 1 << 1;
const SGR_UNDERLINE: u16 = 1 << 2;
const SGR_ITALIC: u16 = 1 << 3;
const SGR_STRIKE: u16 = 1 << 4;
const SGR_REVERSE: u16 = 1 << 5;
const SGR_BLINK: u16 = 1 << 6;
const SGR_CONCEAL: u16 = 1 << 7;
const SGR_OVERLINE: u16 = 1 << 8;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
enum SgrColor {
    #[default]
    None,
    /// Standard or bright ANSI color (`30..=37`, `40..=47`, `90..=97`, `100..=107`).
    Basic(u8),
    /// Extended 256-color sequence with missing index (`\x1B[{base};5;m`).
    IndexedEmpty,
    /// Extended 256-color sequence (`\x1B[{base};5;{index}m`).
    Indexed(u16),
    /// Extended 24-bit color sequence with 0..=3 trailing parameters.
    Rgb0,
    Rgb1(u16),
    Rgb2(u16, u16),
    Rgb3(u16, u16, u16),
    /// Extended color sequence with an unrecognized sub-mode (`\x1B[{base};{sub}m`).
    Other(u16),
}

#[inline]
fn parse_u16_bytes(mut bytes: &[u8]) -> Option<u16> {
    if bytes.first() == Some(&b'+') {
        bytes = &bytes[1..];
    }
    if bytes.is_empty() {
        return None;
    }
    let mut acc: u32 = 0;
    for &b in bytes {
        let digit = b.wrapping_sub(b'0');
        if digit > 9 {
            return None;
        }
        acc = acc * 10 + u32::from(digit);
        if acc > u32::from(u16::MAX) {
            return None;
        }
    }
    Some(acc as u16)
}

#[inline]
fn push_bytes(buf: &mut [u8], pos: &mut usize, src: &[u8]) {
    let end = *pos + src.len();
    buf[*pos..end].copy_from_slice(src);
    *pos = end;
}

#[inline]
fn push_u16(buf: &mut [u8], pos: &mut usize, mut n: u16) {
    if n < 10 {
        buf[*pos] = b'0' + (n as u8);
        *pos += 1;
        return;
    }
    if n < 100 {
        buf[*pos] = b'0' + ((n / 10) as u8);
        buf[*pos + 1] = b'0' + ((n % 10) as u8);
        *pos += 2;
        return;
    }
    if n < 1000 {
        buf[*pos] = b'0' + ((n / 100) as u8);
        let rem = n % 100;
        buf[*pos + 1] = b'0' + ((rem / 10) as u8);
        buf[*pos + 2] = b'0' + ((rem % 10) as u8);
        *pos += 3;
        return;
    }
    let mut digits = [0u8; 5];
    let mut k = 0;
    while n > 0 {
        digits[k] = b'0' + ((n % 10) as u8);
        n /= 10;
        k += 1;
    }
    while k > 0 {
        k -= 1;
        buf[*pos] = digits[k];
        *pos += 1;
    }
}

impl SgrColor {
    #[inline]
    fn is_none(self) -> bool {
        matches!(self, SgrColor::None)
    }

    /// Appends the canonical SGR escape sequence for this color into `buf` (at most 25 bytes).
    #[inline]
    fn write_to_buf(self, base: u8, buf: &mut [u8], pos: &mut usize) {
        match self {
            SgrColor::None => {}
            SgrColor::Basic(code) => {
                push_bytes(buf, pos, b"\x1B[");
                push_u16(buf, pos, u16::from(code));
                buf[*pos] = b'm';
                *pos += 1;
            }
            SgrColor::IndexedEmpty => {
                push_bytes(buf, pos, b"\x1B[");
                push_u16(buf, pos, u16::from(base));
                push_bytes(buf, pos, b";5;m");
            }
            SgrColor::Indexed(index) => {
                push_bytes(buf, pos, b"\x1B[");
                push_u16(buf, pos, u16::from(base));
                push_bytes(buf, pos, b";5;");
                push_u16(buf, pos, index);
                buf[*pos] = b'm';
                *pos += 1;
            }
            SgrColor::Rgb0 => {
                push_bytes(buf, pos, b"\x1B[");
                push_u16(buf, pos, u16::from(base));
                push_bytes(buf, pos, b";2;m");
            }
            SgrColor::Rgb1(r) => {
                push_bytes(buf, pos, b"\x1B[");
                push_u16(buf, pos, u16::from(base));
                push_bytes(buf, pos, b";2;");
                push_u16(buf, pos, r);
                buf[*pos] = b'm';
                *pos += 1;
            }
            SgrColor::Rgb2(r, g) => {
                push_bytes(buf, pos, b"\x1B[");
                push_u16(buf, pos, u16::from(base));
                push_bytes(buf, pos, b";2;");
                push_u16(buf, pos, r);
                buf[*pos] = b';';
                *pos += 1;
                push_u16(buf, pos, g);
                buf[*pos] = b'm';
                *pos += 1;
            }
            SgrColor::Rgb3(r, g, b) => {
                push_bytes(buf, pos, b"\x1B[");
                push_u16(buf, pos, u16::from(base));
                push_bytes(buf, pos, b";2;");
                push_u16(buf, pos, r);
                buf[*pos] = b';';
                *pos += 1;
                push_u16(buf, pos, g);
                buf[*pos] = b';';
                *pos += 1;
                push_u16(buf, pos, b);
                buf[*pos] = b'm';
                *pos += 1;
            }
            SgrColor::Other(sub) => {
                push_bytes(buf, pos, b"\x1B[");
                push_u16(buf, pos, u16::from(base));
                buf[*pos] = b';';
                *pos += 1;
                push_u16(buf, pos, sub);
                buf[*pos] = b'm';
                *pos += 1;
            }
        }
    }

    #[cfg(test)]
    fn fmt_with_base(self, base: u8, f: &mut Formatter<'_>) -> std::fmt::Result {
        let mut buf = [0u8; 32];
        let mut len = 0;
        self.write_to_buf(base, &mut buf, &mut len);
        f.write_str(std::str::from_utf8(&buf[..len]).unwrap())
    }
}

/// Zero-allocation single-pass byte iterator normalizing `;`-separated SGR
/// parameters (including ISO 8613-6 `:`-separated sub-parameters) into a plain
/// `u16` token stream.
struct SgrTokens<'a> {
    bytes: &'a [u8],
    cursor: usize,
    done: bool,
    pending: [u16; 4],
    pos: u8,
    len: u8,
}

impl<'a> SgrTokens<'a> {
    #[inline]
    fn new(parameters: &'a str) -> Self {
        SgrTokens {
            bytes: parameters.as_bytes(),
            cursor: 0,
            done: false,
            pending: [0; 4],
            pos: 0,
            len: 0,
        }
    }

    #[cold]
    fn parse_colon_group(&mut self, code: Option<u16>, sub_bytes: &[u8]) -> Option<u16> {
        let code = code?;
        let mut sub = sub_bytes.split(|&b| b == b':');
        let sub0 = sub.next()?;

        match code {
            4 => {
                // Underline style: 4:0 means no underline, any other
                // style still underlines (re-emitted as plain SGR 4).
                let style = parse_u16_bytes(sub0).unwrap_or(1);
                Some(if style == 0 { 24 } else { 4 })
            }
            38 | 48 | 58 => {
                // Colon-form color: mode 5 takes one palette index,
                // mode 2 takes r;g;b, optionally preceded by a
                // colorspace id (empty or a number) which is dropped.
                let mode = parse_u16_bytes(sub0)?;
                match mode {
                    5 => {
                        let index = sub.next().and_then(parse_u16_bytes)?;
                        self.pending[0] = 5;
                        self.pending[1] = index;
                        self.pos = 0;
                        self.len = 2;
                        Some(code)
                    }
                    2 => {
                        let mut rgb = [0u16; 4];
                        let mut count = 0usize;
                        for p in sub {
                            if p.is_empty() {
                                continue;
                            }
                            if let Some(v) = parse_u16_bytes(p) {
                                if count < 4 {
                                    rgb[count] = v;
                                }
                                count += 1;
                                if count > 4 {
                                    break;
                                }
                            }
                        }
                        let [r, g, b] = match count {
                            3 => [rgb[0], rgb[1], rgb[2]],
                            // A leading colorspace id: drop it.
                            4 => [rgb[1], rgb[2], rgb[3]],
                            _ => return None,
                        };
                        self.pending = [2, r, g, b];
                        self.pos = 0;
                        self.len = 4;
                        Some(code)
                    }
                    _ => None,
                }
            }
            // Other codes have no defined sub-parameters: ignore the
            // whole group rather than applying or resetting anything.
            _ => None,
        }
    }
}

impl Iterator for SgrTokens<'_> {
    type Item = u16;

    #[inline]
    fn next(&mut self) -> Option<u16> {
        if self.pos < self.len {
            let token = self.pending[self.pos as usize];
            self.pos += 1;
            return Some(token);
        }

        let bytes = self.bytes;
        let total = bytes.len();

        while !self.done {
            let start = self.cursor;
            let mut i = start;
            let mut acc: u32 = 0;
            let mut valid = true;
            let mut saw_colon = false;

            while i < total {
                let b = bytes[i];
                if b == b';' {
                    break;
                }
                if b == b':' {
                    saw_colon = true;
                    break;
                }
                let digit = b.wrapping_sub(b'0');
                if digit <= 9 && valid {
                    acc = acc * 10 + u32::from(digit);
                    if acc > u32::from(u16::MAX) {
                        valid = false;
                    }
                } else if i == start && b == b'+' {
                    // Match `str::parse::<u16>()` accepting a leading '+'.
                } else {
                    valid = false;
                }
                i += 1;
            }

            if !saw_colon {
                if i < total {
                    self.cursor = i + 1;
                } else {
                    self.cursor = total;
                    self.done = true;
                }

                if i == start {
                    // An empty parameter means 0 (reset), as before.
                    return Some(0);
                }
                if valid && !(i == start + 1 && bytes[start] == b'+') {
                    return Some(acc as u16);
                }
                // Unparseable group: ignore it instead of resetting.
                continue;
            }

            let code = if i > start && valid && !(i == start + 1 && bytes[start] == b'+') {
                Some(acc as u16)
            } else {
                None
            };
            let sub_start = i + 1;
            let mut end = sub_start;
            while end < total && bytes[end] != b';' {
                end += 1;
            }
            if end < total {
                self.cursor = end + 1;
            } else {
                self.cursor = total;
                self.done = true;
            }

            if let Some(tok) = self.parse_colon_group(code, &bytes[sub_start..end]) {
                return Some(tok);
            }
        }

        None
    }
}

struct Attributes {
    has_sgr_sequences: bool,

    foreground: SgrColor,
    background: SgrColor,
    underlined: SgrColor,

    /// Bitmask of active boolean SGR attributes (`SGR_*`).
    sgr_flags: u16,

    /// The character set to use.
    /// REGEX: `\^[()][AB0-3]`
    charset: String,

    /// A buffer for unknown sequences.
    unknown_buffer: String,

    /// The hyperlink sequence.
    /// FORMAT: \x1B]8;{ID};{URL}\e\\
    ///
    /// `\e\\` may be replaced with BEL `\x07`.
    /// Setting both {ID} and {URL} to an empty string represents no hyperlink.
    hyperlink: String,
}

impl Attributes {
    pub fn new() -> Self {
        Attributes {
            has_sgr_sequences: false,

            foreground: SgrColor::None,
            background: SgrColor::None,
            underlined: SgrColor::None,
            sgr_flags: 0,
            charset: String::new(),
            unknown_buffer: String::new(),
            hyperlink: String::new(),
        }
    }

    #[inline]
    fn is_empty(&self) -> bool {
        self.sgr_flags == 0
            && self.foreground.is_none()
            && self.background.is_none()
            && self.underlined.is_none()
            && self.charset.is_empty()
            && self.hyperlink.is_empty()
    }

    /// Update the attributes with an escape sequence.
    /// Returns `false` if the sequence is unsupported.
    pub fn update(&mut self, sequence: EscapeSequence) -> bool {
        use EscapeSequence::*;
        match sequence {
            Text(_) => return false,
            Unknown(_) => { /* defer to update_with_unsupported */ }
            OSC {
                raw_sequence,
                command,
                ..
            } => {
                if command.starts_with("8;") {
                    return self.update_with_hyperlink(command, raw_sequence);
                }
                /* defer to update_with_unsupported */
            }
            CSI {
                final_byte,
                parameters,
                ..
            } => {
                match final_byte {
                    "m" => return self.update_with_sgr(parameters),
                    _ => {
                        // NOTE(eth-p): We might want to ignore these, since they involve cursor or buffer manipulation.
                        /* defer to update_with_unsupported */
                    }
                }
            }
            NF { nf_sequence, .. } => {
                let mut iter = nf_sequence.chars();
                match iter.next() {
                    Some('(') => return self.update_with_charset('(', iter),
                    Some(')') => return self.update_with_charset(')', iter),
                    _ => { /* defer to update_with_unsupported */ }
                }
            }
        }

        self.update_with_unsupported(sequence.raw())
    }

    fn sgr_reset(&mut self) {
        self.has_sgr_sequences = false;

        self.foreground = SgrColor::None;
        self.background = SgrColor::None;
        self.underlined = SgrColor::None;
        self.sgr_flags = 0;
    }

    fn update_with_sgr(&mut self, parameters: &str) -> bool {
        // SGR parameters are `;`-separated, but ISO 8613-6 also allows
        // `:`-separated sub-parameters, e.g. `4:3` (curly underline) or
        // `38:2::255:0:0` (24-bit color with an empty colorspace id).
        // A sub-parameter group must never be misread as SGR 0: parsing
        // "4:3" as u16 fails, and mapping that failure to 0 used to reset
        // every tracked attribute. Stream normalized `;`-style tokens
        // without allocating.
        let mut iter = SgrTokens::new(parameters);

        self.has_sgr_sequences = true;
        while let Some(p) = iter.next() {
            match p {
                0 => self.sgr_reset(),
                1 => self.sgr_flags |= SGR_BOLD,
                2 => self.sgr_flags |= SGR_DIM,
                3 => self.sgr_flags |= SGR_ITALIC,
                4 => self.sgr_flags |= SGR_UNDERLINE,
                5 | 6 => self.sgr_flags |= SGR_BLINK,
                7 => self.sgr_flags |= SGR_REVERSE,
                8 => self.sgr_flags |= SGR_CONCEAL,
                9 => self.sgr_flags |= SGR_STRIKE,
                23 => self.sgr_flags &= !SGR_ITALIC,
                24 => self.sgr_flags &= !SGR_UNDERLINE,
                25 => self.sgr_flags &= !SGR_BLINK,
                27 => self.sgr_flags &= !SGR_REVERSE,
                28 => self.sgr_flags &= !SGR_CONCEAL,
                29 => self.sgr_flags &= !SGR_STRIKE,
                53 => self.sgr_flags |= SGR_OVERLINE,
                55 => self.sgr_flags &= !SGR_OVERLINE,
                22 => self.sgr_flags &= !(SGR_BOLD | SGR_DIM),
                30..=39 | 90..=97 => self.foreground = Self::parse_color(p, &mut iter),
                40..=49 | 100..=107 => self.background = Self::parse_color(p, &mut iter),
                58..=59 => self.underlined = Self::parse_color(p, &mut iter),
                _ => {
                    // Unsupported SGR sequence.
                    // Be compatible and pretend one just wasn't was provided.
                }
            }
        }

        true
    }

    fn update_with_unsupported(&mut self, sequence: &str) -> bool {
        self.unknown_buffer.push_str(sequence);
        false
    }

    fn update_with_hyperlink(&mut self, command: &str, sequence: &str) -> bool {
        // OSC 8 ; params ; URI -- an empty URI ends the hyperlink (params may be set).
        if command.splitn(3, ';').nth(2).is_none_or(str::is_empty) {
            self.hyperlink.clear();
        } else {
            self.hyperlink.clear();
            self.hyperlink.push_str(sequence);
        }

        true
    }

    fn update_with_charset(&mut self, kind: char, set: impl Iterator<Item = char>) -> bool {
        self.charset = format!("\x1B{kind}{}", set.take(1).collect::<String>());
        true
    }

    fn parse_color(color: u16, parameters: &mut SgrTokens<'_>) -> SgrColor {
        match color % 10 {
            8 => match parameters.next() {
                Some(5) /* 256-color */ => match parameters.next() {
                    Some(index) => SgrColor::Indexed(index),
                    None => SgrColor::IndexedEmpty,
                },
                Some(2) /* 24-bit color */ => match parameters.next() {
                    None => SgrColor::Rgb0,
                    Some(r) => match parameters.next() {
                        None => SgrColor::Rgb1(r),
                        Some(g) => match parameters.next() {
                            None => SgrColor::Rgb2(r, g),
                            Some(b) => SgrColor::Rgb3(r, g, b),
                        },
                    },
                },
                Some(c) => SgrColor::Other(c),
                None => SgrColor::None,
            },
            9 => SgrColor::None,
            _ => SgrColor::Basic(color as u8),
        }
    }

    /// Gets an ANSI escape sequence to reset all the known attributes.
    pub fn to_reset_sequence(&self) -> &'static str {
        // TODO: Enable SGR and charset resets in a later pull request.
        if !self.hyperlink.is_empty() {
            "\x1B]8;;\x1B\\" // Disable hyperlink.
        } else {
            ""
        }
    }
}

impl Attributes {
    #[inline]
    fn write_flags_to_buf(flags: u16, buf: &mut [u8], pos: &mut usize) {
        if flags != 0 {
            if flags & SGR_BOLD != 0 {
                push_bytes(buf, pos, b"\x1B[1m");
            }
            if flags & SGR_DIM != 0 {
                push_bytes(buf, pos, b"\x1B[2m");
            }
            if flags & SGR_UNDERLINE != 0 {
                push_bytes(buf, pos, b"\x1B[4m");
            }
            if flags & SGR_ITALIC != 0 {
                push_bytes(buf, pos, b"\x1B[3m");
            }
            if flags & SGR_STRIKE != 0 {
                push_bytes(buf, pos, b"\x1B[9m");
            }
            if flags & SGR_REVERSE != 0 {
                push_bytes(buf, pos, b"\x1B[7m");
            }
            if flags & SGR_BLINK != 0 {
                push_bytes(buf, pos, b"\x1B[5m");
            }
            if flags & SGR_CONCEAL != 0 {
                push_bytes(buf, pos, b"\x1B[8m");
            }
            if flags & SGR_OVERLINE != 0 {
                push_bytes(buf, pos, b"\x1B[53m");
            }
        }
    }
}

impl Display for Attributes {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        // Max SGR sequence size: 3 * 25 bytes (colors) + 37 bytes (9 flags) = 112 bytes.
        let mut buf = [0u8; 112];
        let mut len = 0;

        self.foreground.write_to_buf(38, &mut buf, &mut len);
        self.background.write_to_buf(48, &mut buf, &mut len);
        self.underlined.write_to_buf(58, &mut buf, &mut len);

        if self.charset.is_empty() {
            Self::write_flags_to_buf(self.sgr_flags, &mut buf, &mut len);
            if len > 0 {
                f.write_str(std::str::from_utf8(&buf[..len]).unwrap())?;
            }
        } else {
            if len > 0 {
                f.write_str(std::str::from_utf8(&buf[..len]).unwrap())?;
            }
            f.write_str(&self.charset)?;
            let mut flag_len = 0;
            Self::write_flags_to_buf(self.sgr_flags, &mut buf, &mut flag_len);
            if flag_len > 0 {
                f.write_str(std::str::from_utf8(&buf[..flag_len]).unwrap())?;
            }
        }

        if !self.hyperlink.is_empty() {
            f.write_str(&self.hyperlink)?;
        }
        Ok(())
    }
}

/// A range of indices for a raw ANSI escape sequence.
#[derive(Debug, PartialEq)]
pub enum EscapeSequenceOffsets {
    Text {
        start: usize,
        end: usize,
    },
    Unknown {
        start: usize,
        end: usize,
    },
    #[allow(clippy::upper_case_acronyms)]
    NF {
        // https://en.wikipedia.org/wiki/ANSI_escape_code#nF_Escape_sequences
        start_sequence: usize,
        start: usize,
        end: usize,
    },
    #[allow(clippy::upper_case_acronyms)]
    OSC {
        // https://en.wikipedia.org/wiki/ANSI_escape_code#OSC_(Operating_System_Command)_sequences
        start_sequence: usize,
        start_command: usize,
        start_terminator: usize,
        end: usize,
    },
    #[allow(clippy::upper_case_acronyms)]
    CSI {
        // https://en.wikipedia.org/wiki/ANSI_escape_code#CSI_(Control_Sequence_Introducer)_sequences
        start_sequence: usize,
        start_parameters: usize,
        start_intermediates: usize,
        start_final_byte: usize,
        end: usize,
    },
}

impl EscapeSequenceOffsets {
    /// Returns the byte-index of the first character in the escape sequence.
    pub fn index_of_start(&self) -> usize {
        use EscapeSequenceOffsets::*;
        match self {
            Text { start, .. } => *start,
            Unknown { start, .. } => *start,
            NF { start_sequence, .. } => *start_sequence,
            OSC { start_sequence, .. } => *start_sequence,
            CSI { start_sequence, .. } => *start_sequence,
        }
    }

    /// Returns the byte-index past the last character in the escape sequence.
    pub fn index_past_end(&self) -> usize {
        use EscapeSequenceOffsets::*;
        match self {
            Text { end, .. } => *end,
            Unknown { end, .. } => *end,
            NF { end, .. } => *end,
            OSC { end, .. } => *end,
            CSI { end, .. } => *end,
        }
    }
}

/// An iterator over the offsets of ANSI/VT escape sequences within a string.
///
/// ## Example
///
/// ```ignore
/// let iter = EscapeSequenceOffsetsIterator::new("\x1B[33mThis is yellow text.\x1B[m");
/// ```
pub struct EscapeSequenceOffsetsIterator<'a> {
    text: &'a str,
    chars: Peekable<OffsetCharIndices<'a>>,
}

/// `CharIndices` over a suffix of the text, reporting indices into the whole text.
struct OffsetCharIndices<'a> {
    base: usize,
    inner: CharIndices<'a>,
}

impl Iterator for OffsetCharIndices<'_> {
    type Item = (usize, char);
    fn next(&mut self) -> Option<Self::Item> {
        self.inner.next().map(|(i, c)| (i + self.base, c))
    }
}

/// Returns the byte index of the first sequence introducer at or after `from`,
/// or the text length if there is none.
fn find_sequence_introducer(text: &str, from: usize) -> usize {
    let bytes = text.as_bytes();
    let mut i = from;
    while let Some(off) = bytes[i..].iter().position(|&b| b == 0x1B || b == 0xC2) {
        i += off;
        // ESC, or the UTF-8 encoding of an 8-bit C1 introducer (0xC2 0x9x).
        if bytes[i] == 0x1B
            || matches!(
                bytes.get(i + 1),
                Some(0x90 | 0x98 | 0x9B | 0x9D | 0x9E | 0x9F)
            )
        {
            return i;
        }
        i += 1;
    }
    bytes.len()
}

impl<'a> EscapeSequenceOffsetsIterator<'a> {
    pub fn new(text: &'a str) -> EscapeSequenceOffsetsIterator<'a> {
        EscapeSequenceOffsetsIterator {
            text,
            chars: OffsetCharIndices {
                base: 0,
                inner: text.char_indices(),
            }
            .peekable(),
        }
    }

    /// Takes values from the iterator while the predicate returns true.
    /// If the predicate returns false, that value is left.
    fn chars_take_while(&mut self, pred: impl Fn(char) -> bool) -> Option<(usize, usize)> {
        self.chars.peek()?;

        let start = self.chars.peek().unwrap().0;
        let mut end: usize = start;
        while let Some((i, c)) = self.chars.peek() {
            if !pred(*c) {
                break;
            }

            end = *i + c.len_utf8();
            self.chars.next();
        }

        Some((start, end))
    }

    fn next_text(&mut self) -> Option<EscapeSequenceOffsets> {
        let start = self.chars.peek()?.0;
        // Scan bytes for the next introducer, then resume char iteration there.
        let end = find_sequence_introducer(self.text, start);
        self.chars = OffsetCharIndices {
            base: end,
            inner: self.text[end..].char_indices(),
        }
        .peekable();
        Some(EscapeSequenceOffsets::Text { start, end })
    }

    fn next_sequence(&mut self) -> Option<EscapeSequenceOffsets> {
        let (start_sequence, c) = self.chars.next().expect("to not be finished");

        // Handle 8-bit C1 introducers as their 7-bit `ESC <x>` equivalents.
        match c {
            '\u{9B}' => return self.next_csi_body(start_sequence),
            '\u{9D}' => return self.next_osc_body(start_sequence),
            '\u{90}' | '\u{98}' | '\u{9E}' | '\u{9F}' => {
                return self.next_string_terminated_body(start_sequence)
            }
            _ => {}
        }

        match self.chars.peek() {
            None => Some(EscapeSequenceOffsets::Unknown {
                start: start_sequence,
                end: start_sequence + c.len_utf8(),
            }),

            Some((_, ']')) => self.next_osc(start_sequence),
            Some((_, '[')) => self.next_csi(start_sequence),
            // 7-bit DCS/SOS/PM/APC: `ESC P/X/^/_` introduces a string body.
            Some((_, 'P' | 'X' | '^' | '_')) => {
                self.chars.next();
                self.next_string_terminated_body(start_sequence)
            }
            Some(&(i, c)) => match c {
                '\x20'..='\x2F' => self.next_nf(start_sequence),
                c => {
                    // Single-byte ESC sequence (RIS, DECSC/DECRC, keypad, VT52 etc.).
                    let end = match self.chars.next() {
                        Some((j, fc)) => j + fc.len_utf8(),
                        None => i + c.len_utf8(),
                    };
                    Some(EscapeSequenceOffsets::Unknown {
                        start: start_sequence,
                        end,
                    })
                }
            },
        }
    }

    fn next_osc(&mut self, start_sequence: usize) -> Option<EscapeSequenceOffsets> {
        let (osc_open_index, osc_open_char) = self.chars.next().expect("to not be finished");
        debug_assert_eq!(osc_open_char, ']');
        let start_command = osc_open_index + osc_open_char.len_utf8();
        Some(self.read_osc_body(start_sequence, start_command))
    }

    /// OSC body parser entered after the 8-bit introducer U+009D was consumed.
    fn next_osc_body(&mut self, start_sequence: usize) -> Option<EscapeSequenceOffsets> {
        let start_command = start_sequence + '\u{9D}'.len_utf8();
        Some(self.read_osc_body(start_sequence, start_command))
    }

    fn read_osc_body(
        &mut self,
        start_sequence: usize,
        start_command: usize,
    ) -> EscapeSequenceOffsets {
        let start_terminator = self.take_string_body();

        EscapeSequenceOffsets::OSC {
            start_sequence,
            start_command,
            start_terminator,
            end: self.take_string_terminator(start_terminator),
        }
    }

    /// DCS/SOS/PM/APC body parser. Emitted as `Unknown` so the body is stripped.
    fn next_string_terminated_body(
        &mut self,
        start_sequence: usize,
    ) -> Option<EscapeSequenceOffsets> {
        let start_terminator = self.take_string_body();

        Some(EscapeSequenceOffsets::Unknown {
            start: start_sequence,
            end: self.take_string_terminator(start_terminator),
        })
    }

    /// Consumes a string body up to BEL, ESC or U+009C and returns where it ends.
    fn take_string_body(&mut self) -> usize {
        match self.chars_take_while(|c| !matches!(c, '\x07' | '\x1B' | '\u{9C}')) {
            Some((_, end)) => end,
            None => self.text.len(),
        }
    }

    /// Consumes a BEL, U+009C or ESC `\` terminator; any other ESC is left for the next sequence.
    fn take_string_terminator(&mut self, start_terminator: usize) -> usize {
        match self.chars.peek() {
            Some(&(i, c @ ('\x07' | '\u{9C}'))) => {
                self.chars.next();
                i + c.len_utf8()
            }
            Some(&(i, '\x1B')) if self.text[i + 1..].starts_with('\\') => {
                self.chars.next();
                self.chars.next();
                i + 2
            }
            _ => start_terminator,
        }
    }

    fn next_csi(&mut self, start_sequence: usize) -> Option<EscapeSequenceOffsets> {
        let (csi_open_index, csi_open_char) = self.chars.next().expect("to not be finished");
        debug_assert_eq!(csi_open_char, '[');
        Some(self.read_csi_body(start_sequence, csi_open_index + csi_open_char.len_utf8()))
    }

    /// CSI body parser entered after the 8-bit introducer U+009B was consumed.
    fn next_csi_body(&mut self, start_sequence: usize) -> Option<EscapeSequenceOffsets> {
        let start_parameters = start_sequence + '\u{9B}'.len_utf8();
        Some(self.read_csi_body(start_sequence, start_parameters))
    }

    fn read_csi_body(
        &mut self,
        start_sequence: usize,
        start_parameters: usize,
    ) -> EscapeSequenceOffsets {
        // Keep iterating while within the range of `0x30-0x3F`.
        let mut start_intermediates: usize = start_parameters;
        if let Some((_, end)) = self.chars_take_while(|c| matches!(c, '\x30'..='\x3F')) {
            start_intermediates = end;
        }

        // Keep iterating while within the range of `0x20-0x2F`.
        let mut start_final_byte: usize = start_intermediates;
        if let Some((_, end)) = self.chars_take_while(|c| matches!(c, '\x20'..='\x2F')) {
            start_final_byte = end;
        }

        // Take the last char.
        let end_of_sequence = match self.chars.next() {
            None => start_final_byte,
            Some((i, c)) => i + c.len_utf8(),
        };

        EscapeSequenceOffsets::CSI {
            start_sequence,
            start_parameters,
            start_intermediates,
            start_final_byte,
            end: end_of_sequence,
        }
    }

    fn next_nf(&mut self, start_sequence: usize) -> Option<EscapeSequenceOffsets> {
        let (nf_open_index, nf_open_char) = self.chars.next().expect("to not be finished");
        debug_assert!(matches!(nf_open_char, '\x20'..='\x2F'));

        let start: usize = nf_open_index;
        let mut end: usize = start;

        // Keep iterating while within the range of `0x20-0x2F`.
        match self.chars_take_while(|c| matches!(c, '\x20'..='\x2F')) {
            Some((_, i)) => end = i,
            None => {
                return Some(EscapeSequenceOffsets::NF {
                    start_sequence,
                    start,
                    end,
                })
            }
        }

        // Get the final byte.
        if let Some((i, c)) = self.chars.next() {
            end = i + c.len_utf8()
        }

        Some(EscapeSequenceOffsets::NF {
            start_sequence,
            start,
            end,
        })
    }
}

impl Iterator for EscapeSequenceOffsetsIterator<'_> {
    type Item = EscapeSequenceOffsets;
    fn next(&mut self) -> Option<Self::Item> {
        match self.chars.peek() {
            Some((_, c)) if is_sequence_introducer(*c) => self.next_sequence(),
            Some((_, _)) => self.next_text(),
            None => None,
        }
    }
}

/// Fast pre-scan for bytes that can start an ANSI/VT escape sequence.
#[inline]
pub(crate) fn has_ansi_introducer(s: &str) -> bool {
    find_sequence_introducer(s, 0) < s.len()
}

/// True for ESC and the 8-bit C1 sequence introducers (DCS/SOS/CSI/OSC/PM/APC).
#[inline]
fn is_sequence_introducer(c: char) -> bool {
    if (c as u32) < 0x80 {
        return c == '\x1B';
    }
    matches!(
        c,
        '\u{90}' | '\u{98}' | '\u{9B}' | '\u{9D}' | '\u{9E}' | '\u{9F}'
    )
}

/// An iterator over ANSI/VT escape sequences within a string.
///
/// ## Example
///
/// ```ignore
/// let iter = EscapeSequenceIterator::new("\x1B[33mThis is yellow text.\x1B[m");
/// ```
pub struct EscapeSequenceIterator<'a> {
    text: &'a str,
    offset_iter: EscapeSequenceOffsetsIterator<'a>,
}

impl<'a> EscapeSequenceIterator<'a> {
    pub fn new(text: &'a str) -> EscapeSequenceIterator<'a> {
        EscapeSequenceIterator {
            text,
            offset_iter: EscapeSequenceOffsetsIterator::new(text),
        }
    }
}

impl<'a> Iterator for EscapeSequenceIterator<'a> {
    type Item = EscapeSequence<'a>;
    fn next(&mut self) -> Option<Self::Item> {
        use EscapeSequenceOffsets::*;
        self.offset_iter.next().map(|offsets| match offsets {
            Unknown { start, end } => EscapeSequence::Unknown(&self.text[start..end]),
            Text { start, end } => EscapeSequence::Text(&self.text[start..end]),
            NF {
                start_sequence,
                start,
                end,
            } => EscapeSequence::NF {
                raw_sequence: &self.text[start_sequence..end],
                nf_sequence: &self.text[start..end],
            },
            OSC {
                start_sequence,
                start_command,
                start_terminator,
                end,
            } => EscapeSequence::OSC {
                raw_sequence: &self.text[start_sequence..end],
                command: &self.text[start_command..start_terminator],
                terminator: &self.text[start_terminator..end],
            },
            CSI {
                start_sequence,
                start_parameters,
                start_intermediates,
                start_final_byte,
                end,
            } => EscapeSequence::CSI {
                raw_sequence: &self.text[start_sequence..end],
                parameters: &self.text[start_parameters..start_intermediates],
                intermediates: &self.text[start_intermediates..start_final_byte],
                final_byte: &self.text[start_final_byte..end],
            },
        })
    }
}

/// A parsed ANSI/VT100 escape sequence.
#[derive(Debug, PartialEq)]
pub enum EscapeSequence<'a> {
    Text(&'a str),
    Unknown(&'a str),
    #[allow(clippy::upper_case_acronyms)]
    NF {
        raw_sequence: &'a str,
        nf_sequence: &'a str,
    },
    #[allow(clippy::upper_case_acronyms)]
    OSC {
        raw_sequence: &'a str,
        command: &'a str,
        terminator: &'a str,
    },
    #[allow(clippy::upper_case_acronyms)]
    CSI {
        raw_sequence: &'a str,
        parameters: &'a str,
        intermediates: &'a str,
        final_byte: &'a str,
    },
}

impl<'a> EscapeSequence<'a> {
    pub fn raw(&self) -> &'a str {
        use EscapeSequence::*;
        match *self {
            Text(raw) => raw,
            Unknown(raw) => raw,
            NF { raw_sequence, .. } => raw_sequence,
            OSC { raw_sequence, .. } => raw_sequence,
            CSI { raw_sequence, .. } => raw_sequence,
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::vscreen::{
        EscapeSequence, EscapeSequenceIterator, EscapeSequenceOffsets,
        EscapeSequenceOffsetsIterator,
    };

    #[test]
    fn test_escape_sequence_offsets_iterator_parses_text() {
        let mut iter = EscapeSequenceOffsetsIterator::new("text");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::Text { start: 0, end: 4 })
        );
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_parses_text_stops_at_esc() {
        let mut iter = EscapeSequenceOffsetsIterator::new("text\x1B[ming");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::Text { start: 0, end: 4 })
        );
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_parses_osc_with_bel() {
        let mut iter = EscapeSequenceOffsetsIterator::new("\x1B]abc\x07");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::OSC {
                start_sequence: 0,
                start_command: 2,
                start_terminator: 5,
                end: 6,
            })
        );
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_parses_osc_with_st() {
        let mut iter = EscapeSequenceOffsetsIterator::new("\x1B]abc\x1B\\");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::OSC {
                start_sequence: 0,
                start_command: 2,
                start_terminator: 5,
                end: 7,
            })
        );
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_parses_osc_thats_broken() {
        let mut iter = EscapeSequenceOffsetsIterator::new("\x1B]ab");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::OSC {
                start_sequence: 0,
                start_command: 2,
                start_terminator: 4,
                end: 4,
            })
        );
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_parses_8bit_csi() {
        let mut iter = EscapeSequenceOffsetsIterator::new("\u{9B}31m");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::CSI {
                start_sequence: 0,
                start_parameters: 2,
                start_intermediates: 4,
                start_final_byte: 4,
                end: 5,
            })
        );
        assert_eq!(iter.next(), None);
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_parses_8bit_osc_with_8bit_st() {
        let mut iter = EscapeSequenceOffsetsIterator::new("\u{9D}0;title\u{9C}");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::OSC {
                start_sequence: 0,
                start_command: 2,
                start_terminator: 9,
                end: 11,
            })
        );
        assert_eq!(iter.next(), None);
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_parses_7bit_dcs_consumes_body() {
        let mut iter = EscapeSequenceOffsetsIterator::new("\x1BP1;0;|payload\x1B\\rest");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::Unknown { start: 0, end: 16 })
        );
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::Text { start: 16, end: 20 })
        );
        assert_eq!(iter.next(), None);
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_8bit_dcs_consumes_body() {
        let mut iter = EscapeSequenceOffsetsIterator::new("\u{90}body\u{9C}rest");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::Unknown { start: 0, end: 8 })
        );
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::Text { start: 8, end: 12 })
        );
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_truncated_dcs_consumes_to_eof() {
        // Unterminated DCS must still be consumed, not emitted as `Text`.
        let input = "\x1BPno-terminator";
        let mut iter = EscapeSequenceOffsetsIterator::new(input);
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::Unknown {
                start: 0,
                end: input.len(),
            })
        );
        assert_eq!(iter.next(), None);
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_parses_csi() {
        let mut iter = EscapeSequenceOffsetsIterator::new("\x1B[m");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::CSI {
                start_sequence: 0,
                start_parameters: 2,
                start_intermediates: 2,
                start_final_byte: 2,
                end: 3
            })
        );
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_parses_csi_with_parameters() {
        let mut iter = EscapeSequenceOffsetsIterator::new("\x1B[1;34m");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::CSI {
                start_sequence: 0,
                start_parameters: 2,
                start_intermediates: 6,
                start_final_byte: 6,
                end: 7
            })
        );
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_parses_csi_with_intermediates() {
        let mut iter = EscapeSequenceOffsetsIterator::new("\x1B[$m");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::CSI {
                start_sequence: 0,
                start_parameters: 2,
                start_intermediates: 2,
                start_final_byte: 3,
                end: 4
            })
        );
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_parses_csi_with_parameters_and_intermediates() {
        let mut iter = EscapeSequenceOffsetsIterator::new("\x1B[1$m");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::CSI {
                start_sequence: 0,
                start_parameters: 2,
                start_intermediates: 3,
                start_final_byte: 4,
                end: 5
            })
        );
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_parses_csi_thats_broken() {
        let mut iter = EscapeSequenceOffsetsIterator::new("\x1B[");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::CSI {
                start_sequence: 0,
                start_parameters: 2,
                start_intermediates: 2,
                start_final_byte: 2,
                end: 2
            })
        );

        let mut iter = EscapeSequenceOffsetsIterator::new("\x1B[1");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::CSI {
                start_sequence: 0,
                start_parameters: 2,
                start_intermediates: 3,
                start_final_byte: 3,
                end: 3
            })
        );

        let mut iter = EscapeSequenceOffsetsIterator::new("\x1B[1$");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::CSI {
                start_sequence: 0,
                start_parameters: 2,
                start_intermediates: 3,
                start_final_byte: 4,
                end: 4
            })
        );
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_parses_nf() {
        let mut iter = EscapeSequenceOffsetsIterator::new("\x1B($0");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::NF {
                start_sequence: 0,
                start: 1,
                end: 4
            })
        );
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_parses_nf_thats_broken() {
        let mut iter = EscapeSequenceOffsetsIterator::new("\x1B(");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::NF {
                start_sequence: 0,
                start: 1,
                end: 1
            })
        );
    }

    #[test]
    fn test_escape_sequence_offsets_iterator_iterates() {
        let mut iter = EscapeSequenceOffsetsIterator::new("text\x1B[33m\x1B]OSC\x07\x1B(0");
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::Text { start: 0, end: 4 })
        );
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::CSI {
                start_sequence: 4,
                start_parameters: 6,
                start_intermediates: 8,
                start_final_byte: 8,
                end: 9
            })
        );
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::OSC {
                start_sequence: 9,
                start_command: 11,
                start_terminator: 14,
                end: 15
            })
        );
        assert_eq!(
            iter.next(),
            Some(EscapeSequenceOffsets::NF {
                start_sequence: 15,
                start: 16,
                end: 18
            })
        );
        assert_eq!(iter.next(), None);
    }

    #[test]
    fn test_escape_sequence_iterator_iterates() {
        let mut iter = EscapeSequenceIterator::new("text\x1B[33m\x1B]OSC\x07\x1B]OSC\x1B\\\x1B(0");
        assert_eq!(iter.next(), Some(EscapeSequence::Text("text")));
        assert_eq!(
            iter.next(),
            Some(EscapeSequence::CSI {
                raw_sequence: "\x1B[33m",
                parameters: "33",
                intermediates: "",
                final_byte: "m",
            })
        );
        assert_eq!(
            iter.next(),
            Some(EscapeSequence::OSC {
                raw_sequence: "\x1B]OSC\x07",
                command: "OSC",
                terminator: "\x07",
            })
        );
        assert_eq!(
            iter.next(),
            Some(EscapeSequence::OSC {
                raw_sequence: "\x1B]OSC\x1B\\",
                command: "OSC",
                terminator: "\x1B\\",
            })
        );
        assert_eq!(
            iter.next(),
            Some(EscapeSequence::NF {
                raw_sequence: "\x1B(0",
                nf_sequence: "(0",
            })
        );
        assert_eq!(iter.next(), None);
    }

    fn format_color(base: u8, color: crate::vscreen::SgrColor) -> String {
        struct Show(u8, crate::vscreen::SgrColor);
        impl std::fmt::Display for Show {
            fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                self.1.fmt_with_base(self.0, f)
            }
        }
        Show(base, color).to_string()
    }

    #[test]
    fn test_sgr_attributes_do_not_leak_into_wrong_field() {
        use crate::vscreen::{SGR_BOLD, SGR_DIM, SGR_ITALIC, SGR_STRIKE, SGR_UNDERLINE};

        let mut attrs = crate::vscreen::Attributes::new();

        // Bold, Dim, Italic, Underline, Strike, Foreground, Background
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[1;2;3;4;9;31;41m",
            parameters: "1;2;3;4;9;31;41",
            intermediates: "",
            final_byte: "m",
        });

        assert_eq!(
            attrs.sgr_flags,
            SGR_BOLD | SGR_DIM | SGR_ITALIC | SGR_UNDERLINE | SGR_STRIKE
        );
        assert_eq!(format_color(38, attrs.foreground), "\x1B[31m");
        assert_eq!(format_color(48, attrs.background), "\x1B[41m");
        assert_eq!(
            attrs.to_string(),
            "\x1B[31m\x1B[41m\x1B[1m\x1B[2m\x1B[4m\x1B[3m\x1B[9m"
        );

        // Bold, Bright Foreground, Bright Background
        attrs.sgr_reset();
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[1;94;103m",
            parameters: "1;94;103",
            intermediates: "",
            final_byte: "m",
        });

        assert_eq!(attrs.sgr_flags, SGR_BOLD);
        assert_eq!(format_color(38, attrs.foreground), "\x1B[94m");
        assert_eq!(format_color(48, attrs.background), "\x1B[103m");
        assert_eq!(attrs.to_string(), "\x1B[94m\x1B[103m\x1B[1m");
    }

    #[test]
    fn test_sgr_strike_is_tracked_and_cleared() {
        let mut attrs = crate::vscreen::Attributes::new();

        // Strikethrough on (SGR 9) must be tracked so it can be re-emitted.
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[9m",
            parameters: "9",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.to_string(), "\x1B[9m");

        // Strikethrough off (SGR 29) must clear it, just like italic (23) and underline (24).
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[29m",
            parameters: "29",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.to_string(), "");
    }

    #[test]
    fn test_has_ansi_introducer() {
        use crate::vscreen::has_ansi_introducer;

        assert!(!has_ansi_introducer("plain ascii text"));
        // 0xC2 0xA9 (copyright sign) is in U+0080..U+00BF but not a C1 introducer.
        assert!(!has_ansi_introducer("Copyright \u{00A9} 2026"));
        assert!(!has_ansi_introducer("\u{0080}\u{008F}\u{00A0}\u{00BF}"));
        assert!(has_ansi_introducer("\x1B[31mred\x1B[0m"));
        assert!(has_ansi_introducer("\u{009B}31mred"));
        for c in ['\u{90}', '\u{98}', '\u{9B}', '\u{9D}', '\u{9E}', '\u{9F}'] {
            assert!(has_ansi_introducer(&format!("x{c}y")));
        }
    }

    #[test]
    fn test_sgr_reverse_is_tracked_and_cleared() {
        let mut attrs = crate::vscreen::Attributes::new();

        // Reverse video on (SGR 7) must be tracked so it can be re-emitted.
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[7m",
            parameters: "7",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.to_string(), "\x1B[7m");

        // Reverse video off (SGR 27) must clear it, just like strikethrough (29).
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[27m",
            parameters: "27",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.to_string(), "");
    }

    #[test]
    fn test_sgr_blink_is_tracked_and_cleared() {
        let mut attrs = crate::vscreen::Attributes::new();

        // Blink on (SGR 5, and rapid blink SGR 6 which terminals treat
        // the same way) must be tracked so it can be re-emitted.
        for code in ["5", "6"] {
            attrs.update(EscapeSequence::CSI {
                raw_sequence: "\x1B[5m",
                parameters: code,
                intermediates: "",
                final_byte: "m",
            });
            assert_eq!(attrs.to_string(), "\x1B[5m", "SGR {code} should set blink");
        }

        // Blink off (SGR 25) must clear it, just like reverse video (27).
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[25m",
            parameters: "25",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.to_string(), "");
    }

    #[test]
    fn test_sgr_conceal_is_tracked_and_cleared() {
        let mut attrs = crate::vscreen::Attributes::new();

        // Conceal on (SGR 8) must be tracked so it can be re-emitted.
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[8m",
            parameters: "8",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.to_string(), "\x1B[8m");

        // Conceal off (SGR 28) must clear it, just like reverse video (27).
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[28m",
            parameters: "28",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.to_string(), "");
    }

    #[test]
    fn test_sgr_overline_is_tracked_and_cleared() {
        let mut attrs = crate::vscreen::Attributes::new();

        // Overline on (SGR 53) must be tracked so it can be re-emitted.
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[53m",
            parameters: "53",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.to_string(), "\x1B[53m");

        // Overline off (SGR 55) must clear it, just like reverse video (27).
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[55m",
            parameters: "55",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.to_string(), "");
    }

    #[test]
    fn test_sgr_reset_clears_blink_conceal_and_overline() {
        use crate::vscreen::{SGR_BLINK, SGR_CONCEAL, SGR_OVERLINE};

        let mut attrs = crate::vscreen::Attributes::new();

        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[5;8;53m",
            parameters: "5;8;53",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.sgr_flags, SGR_BLINK | SGR_CONCEAL | SGR_OVERLINE);
        assert_eq!(attrs.to_string(), "\x1B[5m\x1B[8m\x1B[53m");

        // SGR 0 must clear all three, like every other tracked attribute.
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[0m",
            parameters: "0",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.sgr_flags, 0);
        assert_eq!(attrs.to_string(), "");
    }

    #[test]
    fn test_sgr_colon_form_does_not_reset_attributes() {
        use crate::vscreen::{SGR_BOLD, SGR_UNDERLINE};

        let mut attrs = crate::vscreen::Attributes::new();

        // Bold red, then a colon-form SGR (curly underline, SGR 4:3).
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[1;31m",
            parameters: "1;31",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.sgr_flags, SGR_BOLD);
        assert_eq!(format_color(38, attrs.foreground), "\x1B[31m");

        // The colon sub-parameter must not be misread as a reset (SGR 0):
        // "4:3" fails to parse as u16 and used to be mapped to 0, wiping
        // every tracked attribute.
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[4:3m",
            parameters: "4:3",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.sgr_flags, SGR_BOLD | SGR_UNDERLINE);
        assert_eq!(format_color(38, attrs.foreground), "\x1B[31m");
        assert_eq!(attrs.to_string(), "\x1B[31m\x1B[1m\x1B[4m");
    }

    #[test]
    fn test_sgr_colon_form_underline_off_and_color() {
        use crate::vscreen::{SGR_BOLD, SGR_UNDERLINE};

        let mut attrs = crate::vscreen::Attributes::new();

        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[1;4m",
            parameters: "1;4",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.sgr_flags, SGR_BOLD | SGR_UNDERLINE);

        // SGR 4:0 means "no underline": it clears the underline but must
        // leave the other attributes alone.
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[4:0m",
            parameters: "4:0",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.sgr_flags, SGR_BOLD);

        // Colon-form colors: 24-bit foreground with an empty colorspace id,
        // and a 256-color foreground.
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[38:2::255:0:0m",
            parameters: "38:2::255:0:0",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.sgr_flags, SGR_BOLD);
        assert_eq!(format_color(38, attrs.foreground), "\x1B[38;2;255;0;0m");
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[38:5:200m",
            parameters: "38:5:200",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(format_color(38, attrs.foreground), "\x1B[38;5;200m");
        assert_eq!(attrs.sgr_flags, SGR_BOLD);
    }

    #[test]
    fn test_sgr_colon_form_unknown_code_is_ignored() {
        let mut attrs = crate::vscreen::Attributes::new();

        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[1m",
            parameters: "1",
            intermediates: "",
            final_byte: "m",
        });

        // Superscript (SGR 73) is not tracked; its colon form must be
        // ignored rather than resetting the tracked attributes.
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[73:1m",
            parameters: "73:1",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.to_string(), "\x1B[1m");
    }

    #[test]
    fn test_sgr_colon_form_survives_the_real_parser() {
        // The CSI parser must pass ':' through as part of the parameters,
        // so a curly underline in real input reaches the SGR handler intact.
        let mut style = crate::vscreen::AnsiStyle::new();
        for seq in EscapeSequenceIterator::new("\x1B[1;31m\x1B[4:3m") {
            style.update(seq);
        }
        assert_eq!(style.to_string(), "\x1B[31m\x1B[1m\x1B[4m");
    }

    #[test]
    fn test_osc8_hyperlink_is_tracked_and_closed() {
        for (open, close) in [
            ("\x1B]8;;https://example.com/\x1B\\", "\x1B]8;;\x1B\\"),
            ("\x1B]8;;https://example.com/\x07", "\x1B]8;;\x07"),
            (
                "\x1B]8;id=1;https://example.com/\x1B\\",
                "\x1B]8;id=1;\x1B\\",
            ),
        ] {
            let mut style = crate::vscreen::AnsiStyle::new();

            // Opening a hyperlink must be tracked so it can be re-emitted and closed.
            for seq in EscapeSequenceIterator::new(open) {
                assert!(style.update(seq));
            }
            assert_eq!(style.to_string(), open);
            assert_eq!(style.to_reset_sequence(), "\x1B]8;;\x1B\\");

            // An OSC 8 with an empty URI ends the hyperlink, so nothing is left
            // to re-emit before the next chunk or to close after it.
            for seq in EscapeSequenceIterator::new(close) {
                assert!(style.update(seq));
            }
            assert_eq!(style.to_string(), "", "after {close:?}");
            assert_eq!(style.to_reset_sequence(), "", "after {close:?}");
        }
    }

    fn apply_sgr(attrs: &mut crate::vscreen::Attributes, parameters: &str) {
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "",
            parameters,
            intermediates: "",
            final_byte: "m",
        });
    }

    #[test]
    fn test_parse_u16_bytes_matches_std_parse() {
        use crate::vscreen::parse_u16_bytes;

        for s in [
            "",
            "+",
            "++1",
            "+0",
            "+65535",
            "+65536",
            "0",
            "9",
            "10",
            "99",
            "100",
            "999",
            "1000",
            "65535",
            "65536",
            "99999",
            "00000000065535",
            "00000000065536",
            "1a",
            "-1",
            " 5",
            "5 ",
            "é",
        ] {
            assert_eq!(
                parse_u16_bytes(s.as_bytes()),
                s.parse::<u16>().ok(),
                "mismatch for {s:?}"
            );
        }

        for n in 0u16..=u16::MAX {
            let s = n.to_string();
            assert_eq!(parse_u16_bytes(s.as_bytes()), Some(n));
        }
        for n in [0u16, 1, 9, 10, 99, 100, 999, 1000, 65535] {
            let s = format!("+{n}");
            assert_eq!(parse_u16_bytes(s.as_bytes()), Some(n));
        }
    }

    #[test]
    fn test_sgr_tokens_normalization_edge_cases() {
        use crate::vscreen::SgrTokens;

        let collect = |params: &str| SgrTokens::new(params).collect::<Vec<u16>>();

        assert_eq!(collect(""), vec![0]);
        assert_eq!(collect(";"), vec![0, 0]);
        assert_eq!(collect("1;31;"), vec![1, 31, 0]);
        assert_eq!(collect(";4"), vec![0, 4]);
        assert_eq!(
            collect("+1;+31;+;++2;65536;00000000065535;abc"),
            vec![1, 31, 65535]
        );
        assert_eq!(collect("4:0"), vec![24]);
        assert_eq!(collect("4:3"), vec![4]);
        assert_eq!(collect("4:"), vec![4]);
        assert_eq!(collect("4:bad"), vec![4]);
        assert_eq!(
            collect("38:5:200;48:5:12:extra;58:5:;38:5:65536"),
            vec![38, 5, 200, 48, 5, 12]
        );
        assert_eq!(collect("38:2::255:0:128"), vec![38, 2, 255, 0, 128]);
        assert_eq!(collect("48:2:1:10:20:30"), vec![48, 2, 10, 20, 30]);
        assert_eq!(collect("58:2:bad:4:5:6"), vec![58, 2, 4, 5, 6]);
        assert_eq!(
            collect("38:2:10:20;38:2:1:2:3:4:5;38:3:1:2:3;73:1;abc:2:1:2:3;+:5:1"),
            Vec::<u16>::new()
        );
        assert_eq!(collect("38;38:2::1:2:3"), vec![38, 38, 2, 1, 2, 3]);
    }

    #[test]
    fn test_sgr_color_variants_and_decimal_formatting() {
        use crate::vscreen::{push_u16, Attributes};

        // Exhaustive u16 decimal formatting across all 1..=5 digit paths.
        let mut buf = [0u8; 8];
        for n in 0u16..=u16::MAX {
            let mut pos = 0;
            push_u16(&mut buf, &mut pos, n);
            assert_eq!(std::str::from_utf8(&buf[..pos]).unwrap(), n.to_string());
        }

        let cases: &[(&str, &str)] = &[
            ("30;47;97;107", "\x1B[97m\x1B[107m"),
            ("31;42;58;5;99;39;49;59", ""),
            ("31;38", ""),
            ("38;5", "\x1B[38;5;m"),
            ("48;5", "\x1B[48;5;m"),
            ("58;5", "\x1B[58;5;m"),
            (
                "38;5;0;48;5;255;58;5;65535",
                "\x1B[38;5;0m\x1B[48;5;255m\x1B[58;5;65535m",
            ),
            ("38;2", "\x1B[38;2;m"),
            ("38;2;7", "\x1B[38;2;7m"),
            ("38;2;7;89", "\x1B[38;2;7;89m"),
            ("38;2;0;99;65535", "\x1B[38;2;0;99;65535m"),
            ("38;99;48;0;58;12345", "\x1B[38;99m\x1B[48;0m\x1B[58;12345m"),
            ("38;38:2::1:2:3", "\x1B[38;38m\x1B[1m\x1B[2m\x1B[3m"),
        ];

        for &(params, expected) in cases {
            let mut attrs = Attributes::new();
            apply_sgr(&mut attrs, params);
            assert_eq!(attrs.to_string(), expected, "params={params:?}");
        }
    }

    #[test]
    fn test_sgr_display_order_max_buffer_and_charset_hyperlink() {
        use crate::vscreen::Attributes;

        let mut attrs = Attributes::new();
        // Worst-case 112-byte SGR payload: three 25-byte 24-bit colors + all nine flags (37 bytes).
        apply_sgr(
            &mut attrs,
            "38;2;65535;65535;65535;48;2;65535;65535;65535;58;2;65535;65535;65535;1;2;3;4;5;7;8;9;53",
        );
        let expected_colors =
            "\x1B[38;2;65535;65535;65535m\x1B[48;2;65535;65535;65535m\x1B[58;2;65535;65535;65535m";
        let expected_flags = "\x1B[1m\x1B[2m\x1B[4m\x1B[3m\x1B[9m\x1B[7m\x1B[5m\x1B[8m\x1B[53m";
        assert_eq!(expected_colors.len() + expected_flags.len(), 112);
        assert_eq!(
            attrs.to_string(),
            format!("{expected_colors}{expected_flags}")
        );

        // Adding a hyperlink appends after flags (single-buffer path).
        let link = "\x1B]8;;https://example.com/\x1B\\";
        for seq in EscapeSequenceIterator::new(link) {
            assert!(attrs.update(seq));
        }
        assert_eq!(
            attrs.to_string(),
            format!("{expected_colors}{expected_flags}{link}")
        );

        // Adding a charset interleaves between colors and flags (split-buffer path).
        for seq in EscapeSequenceIterator::new("\x1B(0") {
            assert!(attrs.update(seq));
        }
        assert_eq!(
            attrs.to_string(),
            format!("{expected_colors}\x1B(0{expected_flags}{link}")
        );

        // SGR 22 clears both bold and dim without disturbing the other seven flags.
        apply_sgr(&mut attrs, "22");
        assert_eq!(
            attrs.to_string(),
            format!(
                "{expected_colors}\x1B(0\x1B[4m\x1B[3m\x1B[9m\x1B[7m\x1B[5m\x1B[8m\x1B[53m{link}"
            )
        );
    }

    #[test]
    fn test_ansi_style_is_empty_and_reset_sequence() {
        use crate::vscreen::AnsiStyle;

        let mut style = AnsiStyle::new();
        assert!(style.is_empty());
        assert_eq!(style.to_reset_sequence(), "");

        for seq in EscapeSequenceIterator::new("\x1B[1;31m") {
            assert!(style.update(seq));
        }
        assert!(!style.is_empty());
        assert_eq!(style.to_reset_sequence(), "");

        // Full reset returns `is_empty()` to true so callers skip re-emitting empty styles.
        for seq in EscapeSequenceIterator::new("\x1B[0m") {
            assert!(style.update(seq));
        }
        assert!(style.is_empty());

        // Individual clears also return `is_empty()` to true.
        for seq in EscapeSequenceIterator::new("\x1B[2;38;5;42m\x1B[22;39m") {
            assert!(style.update(seq));
        }
        assert!(style.is_empty());

        // Active hyperlink keeps `is_empty()` false and exposes a static reset sequence.
        for seq in EscapeSequenceIterator::new("\x1B]8;;https://example.com/\x1B\\") {
            assert!(style.update(seq));
        }
        assert!(!style.is_empty());
        assert_eq!(style.to_reset_sequence(), "\x1B]8;;\x1B\\");
        for seq in EscapeSequenceIterator::new("\x1B]8;;\x1B\\") {
            assert!(style.update(seq));
        }
        assert!(style.is_empty());
        assert_eq!(style.to_reset_sequence(), "");

        // Active charset keeps `is_empty()` false even across SGR 0.
        for seq in EscapeSequenceIterator::new("\x1B(0\x1B[0m") {
            assert!(style.update(seq));
        }
        assert!(!style.is_empty());
    }
}
