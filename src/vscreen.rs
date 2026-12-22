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
        self.attributes.is_none()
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

    pub fn to_reset_sequence(&self) -> String {
        match self.attributes {
            Some(ref a) => a.to_reset_sequence(),
            None => String::new(),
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

struct Attributes {
    has_sgr_sequences: bool,

    foreground: String,
    background: String,
    underlined: String,

    /// The character set to use.
    /// REGEX: `\^[()][AB0-3]`
    charset: String,

    /// A buffer for unknown sequences.
    unknown_buffer: String,

    /// ON:  ^[1m
    /// OFF: ^[22m
    bold: String,

    /// ON:  ^[2m
    /// OFF: ^[22m
    dim: String,

    /// ON:  ^[4m
    /// OFF: ^[24m
    underline: String,

    /// ON:  ^[3m
    /// OFF: ^[23m
    italic: String,

    /// ON:  ^[9m
    /// OFF: ^[29m
    strike: String,

    /// ON:  ^[7m
    /// OFF: ^[27m
    reverse: String,

    /// ON:  ^[5m (also ^[6m, rapid blink, which terminals treat the same way)
    /// OFF: ^[25m
    blink: String,

    /// ON:  ^[8m
    /// OFF: ^[28m
    conceal: String,

    /// ON:  ^[53m
    /// OFF: ^[55m
    overline: String,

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

            foreground: "".to_owned(),
            background: "".to_owned(),
            underlined: "".to_owned(),
            charset: "".to_owned(),
            unknown_buffer: "".to_owned(),
            bold: "".to_owned(),
            dim: "".to_owned(),
            underline: "".to_owned(),
            italic: "".to_owned(),
            strike: "".to_owned(),
            reverse: "".to_owned(),
            blink: "".to_owned(),
            conceal: "".to_owned(),
            overline: "".to_owned(),
            hyperlink: "".to_owned(),
        }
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
                terminator,
                ..
            } => {
                // Repeating an unterminated hyperlink would hide the text after it.
                if command.starts_with("8;") && !terminator.is_empty() {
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

        self.foreground.clear();
        self.background.clear();
        self.underlined.clear();
        self.bold.clear();
        self.dim.clear();
        self.underline.clear();
        self.italic.clear();
        self.strike.clear();
        self.reverse.clear();
        self.blink.clear();
        self.conceal.clear();
        self.overline.clear();
    }

    fn update_with_sgr(&mut self, parameters: &str) -> bool {
        // SGR parameters are `;`-separated, but ISO 8613-6 also allows
        // `:`-separated sub-parameters, e.g. `4:3` (curly underline) or
        // `38:2::255:0:0` (24-bit color with an empty colorspace id).
        // A sub-parameter group must never be misread as SGR 0: parsing
        // "4:3" as u16 fails, and mapping that failure to 0 used to reset
        // every tracked attribute. Normalize the groups into a plain
        // `;`-style token stream first.
        let mut tokens: Vec<u16> = Vec::new();
        for group in parameters.split(';') {
            if group.is_empty() {
                // An empty parameter means 0 (reset), as before.
                tokens.push(0);
                continue;
            }
            let mut parts = group.split(':');
            let Some(code) = parts.next().and_then(|p| p.parse::<u16>().ok()) else {
                // Unparseable group: ignore it instead of resetting.
                continue;
            };
            let sub: Vec<&str> = parts.collect();
            if sub.is_empty() {
                tokens.push(code);
                continue;
            }
            match code {
                4 => {
                    // Underline style: 4:0 means no underline, any other
                    // style still underlines (re-emitted as plain SGR 4).
                    let style = sub[0].parse::<u16>().unwrap_or(1);
                    tokens.push(if style == 0 { 24 } else { 4 });
                }
                38 | 48 | 58 => {
                    // Colon-form color: mode 5 takes one palette index,
                    // mode 2 takes r;g;b, optionally preceded by a
                    // colorspace id (empty or a number) which is dropped.
                    let Some(mode) = sub[0].parse::<u16>().ok() else {
                        continue;
                    };
                    match mode {
                        5 => {
                            let Some(index) = sub.get(1).and_then(|p| p.parse::<u16>().ok()) else {
                                continue;
                            };
                            tokens.push(code);
                            tokens.push(5);
                            tokens.push(index);
                        }
                        2 => {
                            let mut rgb: Vec<u16> = sub[1..]
                                .iter()
                                .filter(|p| !p.is_empty())
                                .filter_map(|p| p.parse::<u16>().ok())
                                .collect();
                            if rgb.len() > 3 {
                                // A leading colorspace id: drop it.
                                rgb.remove(0);
                            }
                            if rgb.len() != 3 {
                                continue;
                            }
                            tokens.push(code);
                            tokens.push(2);
                            tokens.extend_from_slice(&rgb);
                        }
                        _ => continue,
                    }
                }
                // Other codes have no defined sub-parameters: ignore the
                // whole group rather than applying or resetting anything.
                _ => continue,
            }
        }

        let mut iter = tokens.into_iter();

        self.has_sgr_sequences = true;
        while let Some(p) = iter.next() {
            match p {
                0 => self.sgr_reset(),
                1 => self.bold = "\x1B[1m".to_owned(),
                2 => self.dim = "\x1B[2m".to_owned(),
                3 => self.italic = "\x1B[3m".to_owned(),
                4 => self.underline = "\x1B[4m".to_owned(),
                5 | 6 => self.blink = "\x1B[5m".to_owned(),
                7 => self.reverse = "\x1B[7m".to_owned(),
                8 => self.conceal = "\x1B[8m".to_owned(),
                9 => self.strike = "\x1B[9m".to_owned(),
                23 => self.italic.clear(),
                24 => self.underline.clear(),
                25 => self.blink.clear(),
                27 => self.reverse.clear(),
                28 => self.conceal.clear(),
                29 => self.strike.clear(),
                53 => self.overline = "\x1B[53m".to_owned(),
                55 => self.overline.clear(),
                22 => {
                    self.bold.clear();
                    self.dim.clear();
                }
                30..=39 => self.foreground = Self::parse_color(p, &mut iter),
                40..=49 => self.background = Self::parse_color(p, &mut iter),
                58..=59 => self.underlined = Self::parse_color(p, &mut iter),
                90..=97 => self.foreground = Self::parse_color(p, &mut iter),
                100..=107 => self.background = Self::parse_color(p, &mut iter),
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

    fn update_with_charset(&mut self, kind: char, mut set: impl Iterator<Item = char>) -> bool {
        // Repeating a sequence without a character set would swallow the text after it.
        let Some(set) = set.next() else {
            return false;
        };
        self.charset = format!("\x1B{kind}{set}");
        true
    }

    fn parse_color(color: u16, parameters: &mut dyn Iterator<Item = u16>) -> String {
        match color % 10 {
            8 => match parameters.next() {
                Some(5) /* 256-color */ => format!("\x1B[{color};5;{}m", join(";", 1, parameters)),
                Some(2) /* 24-bit color */ => format!("\x1B[{color};2;{}m", join(";", 3, parameters)),
                Some(c) => format!("\x1B[{color};{c}m"),
                _ => "".to_owned(),
            },
            9 => "".to_owned(),
            _ => format!("\x1B[{color}m"),
        }
    }

    /// Gets an ANSI escape sequence to reset all the known attributes.
    pub fn to_reset_sequence(&self) -> String {
        let mut buf = String::with_capacity(17);

        // TODO: Enable me in a later pull request.
        // if self.has_sgr_sequences {
        //     buf.push_str("\x1B[m");
        // }

        if !self.hyperlink.is_empty() {
            buf.push_str("\x1B]8;;\x1B\\"); // Disable hyperlink.
        }

        // TODO: Enable me in a later pull request.
        // if !self.charset.is_empty() {
        //     // https://espterm.github.io/docs/VT100%20escape%20codes.html
        //     buf.push_str("\x1B(B\x1B)B"); // setusg0 and setusg1
        // }

        buf
    }
}

impl Display for Attributes {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{}{}{}{}{}{}{}{}{}{}{}{}{}{}",
            self.foreground,
            self.background,
            self.underlined,
            self.charset,
            self.bold,
            self.dim,
            self.underline,
            self.italic,
            self.strike,
            self.reverse,
            self.blink,
            self.conceal,
            self.overline,
            self.hyperlink,
        )
    }
}

fn join(
    delimiter: &str,
    limit: usize,
    iterator: &mut dyn Iterator<Item = impl ToString>,
) -> String {
    iterator
        .take(limit)
        .map(|i| i.to_string())
        .collect::<Vec<String>>()
        .join(delimiter)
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
    /// Characters before the trailing line terminator, so that an incomplete
    /// sequence at the end of a line cannot consume it.
    chars: Peekable<OffsetCharIndices<'a>>,
    /// Start of the trailing line terminator, or the text length if there is
    /// none or it was already returned.
    terminator_start: usize,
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
        let body = text
            .strip_suffix("\r\n")
            .or_else(|| text.strip_suffix('\n'))
            .unwrap_or(text);
        EscapeSequenceOffsetsIterator {
            text,
            chars: OffsetCharIndices {
                base: 0,
                inner: body.char_indices(),
            }
            .peekable(),
            terminator_start: body.len(),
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
        // Text that reaches the end of the line includes the line terminator.
        self.terminator_start = self.terminator_start.max(end);
        self.chars = OffsetCharIndices {
            base: end,
            inner: self.text[end..self.terminator_start].char_indices(),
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
            None => self.terminator_start,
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
        let mut end: usize = start + nf_open_char.len_utf8();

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
            None if self.terminator_start < self.text.len() => {
                let start = self.terminator_start;
                self.terminator_start = self.text.len();
                Some(EscapeSequenceOffsets::Text {
                    start,
                    end: self.text.len(),
                })
            }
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
                end: 2
            })
        );
    }

    #[test]
    fn test_incomplete_escape_sequence_does_not_consume_line_terminator() {
        for sequence in [
            "\x1B",
            "\x1B[",
            "\x1B[3",
            "\x1B(",
            "\x1B]0;title",
            "\x1B]8;;https://example.com/",
            "\x1BPq",
            "\u{9B}",
            "\u{9D}0;title",
        ] {
            for terminator in ["\n", "\r\n"] {
                let line = format!("text{sequence}{terminator}");
                let chunks: Vec<_> = EscapeSequenceIterator::new(&line).collect();
                assert_eq!(chunks.len(), 3, "{line:?}: {chunks:?}");
                assert_eq!(chunks[1].raw(), sequence);
                assert_eq!(chunks[2], EscapeSequence::Text(terminator));

                // An incomplete sequence is not a style to repeat on later lines.
                let mut style = crate::vscreen::AnsiStyle::new();
                for chunk in chunks {
                    style.update(chunk);
                }
                assert_eq!(style.to_string(), "", "{line:?}");
            }
        }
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

    #[test]
    fn test_sgr_attributes_do_not_leak_into_wrong_field() {
        let mut attrs = crate::vscreen::Attributes::new();

        // Bold, Dim, Italic, Underline, Strike, Foreground, Background
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[1;2;3;4;9;31;41m",
            parameters: "1;2;3;4;9;31;41",
            intermediates: "",
            final_byte: "m",
        });

        assert_eq!(attrs.bold, "\x1B[1m");
        assert_eq!(attrs.dim, "\x1B[2m");
        assert_eq!(attrs.italic, "\x1B[3m");
        assert_eq!(attrs.underline, "\x1B[4m");
        assert_eq!(attrs.strike, "\x1B[9m");
        assert_eq!(attrs.foreground, "\x1B[31m");
        assert_eq!(attrs.background, "\x1B[41m");

        // Bold, Bright Foreground, Bright Background
        attrs.sgr_reset();
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[1;94;103m",
            parameters: "1;94;103",
            intermediates: "",
            final_byte: "m",
        });

        assert_eq!(attrs.bold, "\x1B[1m");
        assert_eq!(attrs.foreground, "\x1B[94m");
        assert_eq!(attrs.background, "\x1B[103m");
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
        assert_eq!(attrs.strike, "\x1B[9m");

        // Strikethrough off (SGR 29) must clear it, just like italic (23) and underline (24).
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[29m",
            parameters: "29",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.strike, "");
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
        assert_eq!(attrs.reverse, "\x1B[7m");

        // Reverse video off (SGR 27) must clear it, just like strikethrough (29).
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[27m",
            parameters: "27",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.reverse, "");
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
            assert_eq!(attrs.blink, "\x1B[5m", "SGR {code} should set blink");
        }

        // Blink off (SGR 25) must clear it, just like reverse video (27).
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[25m",
            parameters: "25",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.blink, "");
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
        assert_eq!(attrs.conceal, "\x1B[8m");

        // Conceal off (SGR 28) must clear it, just like reverse video (27).
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[28m",
            parameters: "28",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.conceal, "");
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
        assert_eq!(attrs.overline, "\x1B[53m");

        // Overline off (SGR 55) must clear it, just like reverse video (27).
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[55m",
            parameters: "55",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.overline, "");
    }

    #[test]
    fn test_sgr_reset_clears_blink_conceal_and_overline() {
        let mut attrs = crate::vscreen::Attributes::new();

        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[5;8;53m",
            parameters: "5;8;53",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.blink, "\x1B[5m");
        assert_eq!(attrs.conceal, "\x1B[8m");
        assert_eq!(attrs.overline, "\x1B[53m");

        // SGR 0 must clear all three, like every other tracked attribute.
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[0m",
            parameters: "0",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.blink, "");
        assert_eq!(attrs.conceal, "");
        assert_eq!(attrs.overline, "");
    }

    #[test]
    fn test_sgr_colon_form_does_not_reset_attributes() {
        let mut attrs = crate::vscreen::Attributes::new();

        // Bold red, then a colon-form SGR (curly underline, SGR 4:3).
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[1;31m",
            parameters: "1;31",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.bold, "\x1B[1m");
        assert_eq!(attrs.foreground, "\x1B[31m");

        // The colon sub-parameter must not be misread as a reset (SGR 0):
        // "4:3" fails to parse as u16 and used to be mapped to 0, wiping
        // every tracked attribute.
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[4:3m",
            parameters: "4:3",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.bold, "\x1B[1m");
        assert_eq!(attrs.foreground, "\x1B[31m");
        assert_eq!(attrs.underline, "\x1B[4m");
    }

    #[test]
    fn test_sgr_colon_form_underline_off_and_color() {
        let mut attrs = crate::vscreen::Attributes::new();

        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[1;4m",
            parameters: "1;4",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.bold, "\x1B[1m");
        assert_eq!(attrs.underline, "\x1B[4m");

        // SGR 4:0 means "no underline": it clears the underline but must
        // leave the other attributes alone.
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[4:0m",
            parameters: "4:0",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.bold, "\x1B[1m");
        assert_eq!(attrs.underline, "");

        // Colon-form colors: 24-bit foreground with an empty colorspace id,
        // and a 256-color foreground.
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[38:2::255:0:0m",
            parameters: "38:2::255:0:0",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.bold, "\x1B[1m");
        assert_eq!(attrs.foreground, "\x1B[38;2;255;0;0m");
        attrs.update(EscapeSequence::CSI {
            raw_sequence: "\x1B[38:5:200m",
            parameters: "38:5:200",
            intermediates: "",
            final_byte: "m",
        });
        assert_eq!(attrs.foreground, "\x1B[38;5;200m");
        assert_eq!(attrs.bold, "\x1B[1m");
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
        assert_eq!(attrs.bold, "\x1B[1m");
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
}
