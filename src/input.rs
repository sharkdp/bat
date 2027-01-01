use std::convert::TryFrom;
use std::fs;
use std::fs::File;
use std::io::{self, BufRead, BufReader, Read, Seek};
use std::path::{Path, PathBuf};

use clircle::Identifier;
use content_inspector::{self, ContentType};

use crate::error::*;

const CONTENT_INSPECTION_LIMIT: usize = 1024;

/// Whether `input` is the file that stdout writes to and has content left to read. Reading it
/// would then also read back the output, without end. This is the same check that `cat` does.
///
/// Pipes, terminals and devices such as `NUL` are never a circle.
fn is_io_circle(stdout: &Identifier, input: io::Result<File>) -> bool {
    let has_content_left = |file: &mut File| -> io::Result<bool> {
        let metadata = file.metadata()?;
        Ok(metadata.is_file() && file.stream_position()? < metadata.len())
    };
    input.is_ok_and(|mut file| {
        has_content_left(&mut file).unwrap_or(false)
            && Identifier::try_from(file).is_ok_and(|input| input == *stdout)
    })
}

/// Returns an error if reading stdin would also read back what is written to stdout.
pub(crate) fn check_stdin_for_io_circle(stdout: Option<&Identifier>) -> Result<()> {
    #[cfg(unix)]
    use std::os::fd::AsFd;
    #[cfg(windows)]
    use std::os::windows::io::AsHandle;

    let Some(stdout) = stdout else { return Ok(()) };
    #[cfg(unix)]
    let stdin = io::stdin().as_fd().try_clone_to_owned();
    #[cfg(windows)]
    let stdin = io::stdin().as_handle().try_clone_to_owned();

    if is_io_circle(stdout, stdin.map(File::from)) {
        return Err("IO circle detected. The input from stdin is also an output. Aborting to avoid infinite loop.".into());
    }
    Ok(())
}

/// A description of an Input source.
/// This tells bat how to refer to the input.
#[derive(Clone)]
pub struct InputDescription {
    pub(crate) name: String,

    /// The input title.
    /// This replaces the name if provided.
    title: Option<String>,

    /// The input kind.
    kind: Option<String>,

    /// A summary description of the input.
    /// Defaults to "{kind} '{name}'"
    summary: Option<String>,
}

impl InputDescription {
    /// Creates a description for an input.
    pub fn new(name: impl Into<String>) -> Self {
        InputDescription {
            name: name.into(),
            title: None,
            kind: None,
            summary: None,
        }
    }

    pub fn set_kind(&mut self, kind: Option<String>) {
        self.kind = kind;
    }

    pub fn set_summary(&mut self, summary: Option<String>) {
        self.summary = summary;
    }

    pub fn set_title(&mut self, title: Option<String>) {
        self.title = title;
    }

    pub fn title(&self) -> &String {
        match &self.title {
            Some(title) => title,
            None => &self.name,
        }
    }

    pub fn kind(&self) -> Option<&String> {
        self.kind.as_ref()
    }

    pub fn summary(&self) -> String {
        self.summary.clone().unwrap_or_else(|| match &self.kind {
            None => self.name.clone(),
            Some(kind) => format!("{} '{}'", kind.to_lowercase(), self.name),
        })
    }
}

pub(crate) enum InputKind<'a> {
    OrdinaryFile(PathBuf),
    StdIn,
    CustomReader(Box<dyn Read + 'a>),
}

impl InputKind<'_> {
    pub fn description(&self) -> InputDescription {
        match self {
            InputKind::OrdinaryFile(ref path) => InputDescription::new(path.to_string_lossy()),
            InputKind::StdIn => InputDescription::new("STDIN"),
            InputKind::CustomReader(_) => InputDescription::new("READER"),
        }
    }
}

#[derive(Clone, Default)]
pub(crate) struct InputMetadata {
    pub(crate) user_provided_name: Option<PathBuf>,
    pub(crate) size: Option<u64>,
}

pub struct Input<'a> {
    pub(crate) unbuffered: bool,
    pub(crate) kind: InputKind<'a>,
    pub(crate) metadata: InputMetadata,
    pub(crate) description: InputDescription,
}

pub(crate) enum OpenedInputKind {
    OrdinaryFile(PathBuf),
    StdIn,
    CustomReader,
}

pub(crate) struct OpenedInput<'a> {
    pub(crate) kind: OpenedInputKind,
    pub(crate) metadata: InputMetadata,
    pub(crate) reader: InputReader<'a>,
    pub(crate) description: InputDescription,
}

impl OpenedInput<'_> {
    /// Get the path of the file:
    /// If this was set by the metadata, that will take priority.
    /// If it wasn't, it will use the real file path (if available).
    pub(crate) fn path(&self) -> Option<&PathBuf> {
        self.metadata
            .user_provided_name
            .as_ref()
            .or(match self.kind {
                OpenedInputKind::OrdinaryFile(ref path) => Some(path),
                _ => None,
            })
    }
}

impl<'a> Input<'a> {
    pub fn ordinary_file(path: impl AsRef<Path>) -> Self {
        Self::_ordinary_file(path.as_ref())
    }

    fn _ordinary_file(path: &Path) -> Self {
        let kind = InputKind::OrdinaryFile(path.to_path_buf());
        let metadata = InputMetadata {
            size: fs::metadata(path).map(|m| m.len()).ok(),
            ..InputMetadata::default()
        };

        Input {
            unbuffered: false,
            description: kind.description(),
            metadata,
            kind,
        }
    }

    pub fn stdin() -> Self {
        let kind = InputKind::StdIn;
        Input {
            unbuffered: false,
            description: kind.description(),
            metadata: InputMetadata::default(),
            kind,
        }
    }

    pub fn from_reader(reader: Box<dyn Read + 'a>) -> Self {
        let kind = InputKind::CustomReader(reader);
        Input {
            unbuffered: false,
            description: kind.description(),
            metadata: InputMetadata::default(),
            kind,
        }
    }

    pub fn is_stdin(&self) -> bool {
        matches!(self.kind, InputKind::StdIn)
    }

    pub fn with_name(self, provided_name: Option<impl AsRef<Path>>) -> Self {
        self._with_name(provided_name.as_ref().map(|it| it.as_ref()))
    }

    fn _with_name(mut self, provided_name: Option<&Path>) -> Self {
        if let Some(name) = provided_name {
            self.description.name = name.to_string_lossy().to_string()
        }

        self.metadata.user_provided_name = provided_name.map(|n| n.to_owned());
        self
    }

    pub fn description(&self) -> &InputDescription {
        &self.description
    }

    pub fn description_mut(&mut self) -> &mut InputDescription {
        &mut self.description
    }

    pub(crate) fn open<R: BufRead + 'a>(
        self,
        stdin: R,
        stdout_identifier: Option<&Identifier>,
    ) -> Result<OpenedInput<'a>> {
        let description = self.description().clone();
        match self.kind {
            InputKind::StdIn => {
                check_stdin_for_io_circle(stdout_identifier)?;

                Ok(OpenedInput {
                    kind: OpenedInputKind::StdIn,
                    description,
                    metadata: self.metadata,
                    reader: InputReader::try_new(stdin, self.unbuffered)?,
                })
            }

            InputKind::OrdinaryFile(path) => Ok(OpenedInput {
                kind: OpenedInputKind::OrdinaryFile(path.clone()),
                description,
                metadata: self.metadata,
                reader: {
                    let path_display =
                        crate::preprocessor::sanitize_for_terminal(&path.to_string_lossy());
                    let is_directory_error = || format!("'{path_display}' is a directory.");
                    let file = File::open(&path).map_err(|e| {
                        // On Windows, opening a directory already fails with "Access is denied".
                        if cfg!(windows) && path.is_dir() {
                            is_directory_error()
                        } else {
                            format!("'{path_display}': {e}")
                        }
                    })?;
                    if file.metadata()?.is_dir() {
                        return Err(is_directory_error().into());
                    }

                    if stdout_identifier
                        .is_some_and(|stdout| is_io_circle(stdout, file.try_clone()))
                    {
                        return Err(format!(
                            "IO circle detected. The input from '{path_display}' is also an output. Aborting to avoid infinite loop.",
                        )
                        .into());
                    }

                    InputReader::try_new(BufReader::new(file), self.unbuffered)?
                },
            }),
            InputKind::CustomReader(reader) => Ok(OpenedInput {
                description,
                kind: OpenedInputKind::CustomReader,
                metadata: self.metadata,
                reader: InputReader::try_new(BufReader::new(reader), self.unbuffered)?,
            }),
        }
    }
}

pub(crate) struct InputReader<'a> {
    inner: Box<dyn BufRead + 'a>,
    pub(crate) first_line: Vec<u8>,
    pub(crate) content_type: Option<ContentType>,
    unbuffered: bool,
}

impl<'a> InputReader<'a> {
    #[cfg(test)]
    pub(crate) fn new<R: BufRead + 'a>(reader: R) -> InputReader<'a> {
        Self::try_new(reader, false).expect("reading the first line failed")
    }

    pub(crate) fn try_new<R: BufRead + 'a>(
        mut reader: R,
        unbuffered: bool,
    ) -> io::Result<InputReader<'a>> {
        // Inspect the buffered prefix before splitting out the first line so an
        // early newline in binary data does not shorten the inspected content.
        let (buffered_prefix_len, content_type) = {
            let buffered = reader.fill_buf()?;
            let prefix = &buffered[..buffered.len().min(CONTENT_INSPECTION_LIMIT)];
            (prefix.len(), inspect_content_type(prefix))
        };

        let mut first_line = vec![];
        if buffered_prefix_len > 0 {
            if unbuffered {
                // The first read must not wait for a newline on a live stream either.
                Self::read_line_unbuffered(&mut reader, &mut first_line)?;

                // A UTF-16 byte order mark can span two reads.
                if matches!(first_line.as_slice(), [0xFF | 0xFE]) {
                    reader.by_ref().take(1).read_to_end(&mut first_line)?;
                }
            } else {
                reader.read_until(b'\n', &mut first_line)?;
            }
        }

        // A small buffer may expose fewer bytes than the first line provides.
        let first_line_prefix_len = first_line.len().min(CONTENT_INSPECTION_LIMIT);
        let content_type = if first_line_prefix_len > buffered_prefix_len {
            inspect_content_type(&first_line[..first_line_prefix_len])
        } else {
            content_type
        };

        if content_type == Some(ContentType::UTF_16LE) {
            read_utf16_line(&mut reader, &mut first_line, 0x00, 0x0A)?;
        } else if content_type == Some(ContentType::UTF_16BE)
            // In UTF-16BE a newline is encoded as 0x00 0x0A, so `read_until(b'\n')` above
            // may already have read a complete first line. Only keep reading if it did not
            // (e.g. the 0x0A byte was part of another character such as U+4E0A).
            && !(first_line.len() % 2 == 0 && first_line.ends_with(&[0x00, 0x0A]))
        {
            read_utf16_line(&mut reader, &mut first_line, 0x0A, 0x00)?;
        }

        Ok(InputReader {
            inner: Box::new(reader),
            first_line,
            content_type,
            unbuffered,
        })
    }

    pub(crate) fn read_line(&mut self, buf: &mut Vec<u8>) -> io::Result<bool> {
        if !self.first_line.is_empty() {
            buf.append(&mut self.first_line);
            return Ok(true);
        }

        if self.content_type == Some(ContentType::UTF_16LE) {
            return read_utf16_line(&mut self.inner, buf, 0x00, 0x0A);
        }
        if self.content_type == Some(ContentType::UTF_16BE) {
            return read_utf16_line(&mut self.inner, buf, 0x0A, 0x00);
        }

        if self.unbuffered {
            return Self::read_line_unbuffered(&mut *self.inner, buf);
        }

        let res = self.inner.read_until(b'\n', buf).map(|size| size > 0)?;
        Ok(res)
    }

    fn read_line_unbuffered(reader: &mut dyn BufRead, buf: &mut Vec<u8>) -> io::Result<bool> {
        let start = buf.len();
        loop {
            let available = reader.fill_buf()?;
            if available.is_empty() {
                return Ok(!buf.is_empty());
            }
            // A broken sequence must not consume the start of the next character.
            if buf.len() > start && !matches!(available[0], 0x80..=0xBF) {
                return Ok(true);
            }
            if let Some(pos) = available.iter().position(|&b| b == b'\n') {
                buf.extend_from_slice(&available[..=pos]);
                reader.consume(pos + 1);
                return Ok(true);
            }

            // The printer decodes each chunk separately. Leave an incomplete
            // UTF-8 suffix in the reader unless there is no complete character yet.
            let previous_len = buf.len();
            buf.extend_from_slice(available);
            match std::str::from_utf8(&buf[start..]) {
                Err(err) if err.error_len().is_none() => {
                    if err.valid_up_to() == 0 {
                        let len = available.len();
                        reader.consume(len);
                        continue;
                    }
                    buf.truncate(start + err.valid_up_to());
                }
                _ => {}
            }
            reader.consume(buf.len() - previous_len);
            return Ok(true);
        }
    }
}

fn inspect_content_type(first_line: &[u8]) -> Option<ContentType> {
    if first_line.is_empty() {
        return None;
    }

    let content_type = content_inspector::inspect(first_line);
    if content_type == ContentType::UTF_8 && has_zip_signature(first_line) {
        Some(ContentType::BINARY)
    } else {
        Some(content_type)
    }
}

fn has_zip_signature(bytes: &[u8]) -> bool {
    [b"PK\x03\x04", b"PK\x05\x06", b"PK\x07\x08"]
        .into_iter()
        .any(|signature| bytes.starts_with(signature))
}

fn read_utf16_line<R: BufRead>(
    reader: &mut R,
    buf: &mut Vec<u8>,
    read_until_char: u8,
    preceded_by_char: u8,
) -> io::Result<bool> {
    loop {
        let mut temp = Vec::new();
        let n = reader.read_until(read_until_char, &mut temp)?;
        if n == 0 {
            // EOF reached
            break;
        }
        buf.extend_from_slice(&temp);
        if buf.len() >= 2
            && buf.len().is_multiple_of(2)
            && buf[buf.len() - 2] == preceded_by_char
            && buf[buf.len() - 1] == read_until_char
        {
            // end of line found
            break;
        }
        // end of line not found, keep going
    }
    Ok(!buf.is_empty())
}

#[test]
fn basic() {
    let content = b"#!/bin/bash\necho hello";
    let mut reader = InputReader::new(&content[..]);

    assert_eq!(b"#!/bin/bash\n", &reader.first_line[..]);

    let mut buffer = vec![];

    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(res.unwrap());
    assert_eq!(b"#!/bin/bash\n", &buffer[..]);

    buffer.clear();

    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(res.unwrap());
    assert_eq!(b"echo hello", &buffer[..]);

    buffer.clear();

    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(!res.unwrap());
    assert!(buffer.is_empty());
}

#[test]
fn zip_magic_headers_are_treated_as_binary() {
    for content in [b"PK\x03\x04hello", b"PK\x05\x06hello", b"PK\x07\x08hello"] {
        let reader = InputReader::new(&content[..]);
        assert_eq!(Some(ContentType::BINARY), reader.content_type);
    }
}

#[test]
fn non_zip_pk_prefix_is_not_treated_as_binary() {
    assert_eq!(
        Some(ContentType::UTF_8),
        inspect_content_type(b"PK\x03\x03hello")
    );
}

#[test]
fn binary_detection_scans_beyond_first_line_and_preserves_input() {
    let mut content = vec![b'a'; CONTENT_INSPECTION_LIMIT + 1];
    content[1] = b'\n';
    content[CONTENT_INSPECTION_LIMIT - 1] = 0;

    let mut reader = InputReader::new(&content[..]);
    assert_eq!(Some(ContentType::BINARY), reader.content_type);

    let mut replayed = Vec::new();
    while reader.read_line(&mut replayed).unwrap() {}
    assert_eq!(content, replayed);

    drop(reader);

    content[CONTENT_INSPECTION_LIMIT - 1] = b'a';
    content[CONTENT_INSPECTION_LIMIT] = 0;

    let reader = InputReader::new(&content[..]);
    assert_eq!(Some(ContentType::UTF_8), reader.content_type);
}

#[test]
fn input_detection_inspects_the_first_line_when_the_buffer_is_small() {
    let content = b"text\0binary\nnext line";
    let reader = BufReader::with_capacity(4, &content[..]);
    let mut reader = InputReader::new(reader);

    assert_eq!(Some(ContentType::BINARY), reader.content_type);
    let mut replayed = Vec::new();
    while reader.read_line(&mut replayed).unwrap() {}
    assert_eq!(content, &replayed[..]);
}

#[test]
fn input_detection_does_not_read_twice() {
    struct OneRead(Option<&'static [u8]>);

    impl Read for OneRead {
        fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
            match self.0.take() {
                None => Err(io::Error::new(
                    io::ErrorKind::WouldBlock,
                    "no more data is available yet",
                )),
                Some(content) => {
                    buf[..content.len()].copy_from_slice(content);
                    Ok(content.len())
                }
            }
        }
    }

    for (content, unbuffered, expected) in [
        (&b"text\n"[..], false, Some(ContentType::UTF_8)),
        (&b""[..], false, None),
        (&b"text"[..], true, Some(ContentType::UTF_8)),
        (&b""[..], true, None),
    ] {
        let input =
            InputReader::try_new(BufReader::new(OneRead(Some(content))), unbuffered).unwrap();
        assert_eq!(expected, input.content_type);
        assert_eq!(content, input.first_line);
    }
}

#[test]
fn input_open_returns_initial_read_errors() {
    struct FailingRead;

    impl Read for FailingRead {
        fn read(&mut self, _buf: &mut [u8]) -> io::Result<usize> {
            Err(io::Error::other("initial read failed"))
        }
    }

    let input = Input::from_reader(Box::new(FailingRead));
    let result = input.open(io::empty(), None);

    assert!(result.is_err());
    assert!(result
        .err()
        .unwrap()
        .to_string()
        .contains("initial read failed"));
}

#[test]
fn utf16le() {
    let content = b"\xFF\xFE\x73\x00\x0A\x00\x64\x00";
    let mut reader = InputReader::new(&content[..]);

    assert_eq!(b"\xFF\xFE\x73\x00\x0A\x00", &reader.first_line[..]);

    let mut buffer = vec![];

    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(res.unwrap());
    assert_eq!(b"\xFF\xFE\x73\x00\x0A\x00", &buffer[..]);

    buffer.clear();

    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(res.unwrap());
    assert_eq!(b"\x64\x00", &buffer[..]);

    buffer.clear();

    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(!res.unwrap());
    assert!(buffer.is_empty());
}

#[test]
fn unbuffered_preserves_split_first_character_and_bom() {
    for (content, expected) in [
        ("🐈".as_bytes(), ContentType::UTF_8),
        (b"\xEF\xBB\xBF", ContentType::UTF_8_BOM),
        (b"\xFF\xFEa\0\n\0", ContentType::UTF_16LE),
        (b"\xFE\xFF\0a\0\n", ContentType::UTF_16BE),
    ] {
        let input = InputReader::try_new(BufReader::with_capacity(1, content), true).unwrap();
        assert_eq!(Some(expected), input.content_type);
        assert_eq!(content, input.first_line);
    }
}

#[test]
fn unbuffered_preserves_utf8_across_partial_reads() {
    let content = "abxé🐈\n";
    for capacity in 1..=4 {
        let mut input =
            InputReader::try_new(BufReader::with_capacity(capacity, content.as_bytes()), true)
                .unwrap();
        let mut output = String::new();
        let mut chunk = vec![];
        while input.read_line(&mut chunk).unwrap() {
            output.push_str(std::str::from_utf8(&chunk).unwrap());
            chunk.clear();
        }
        assert_eq!(content, output);
    }
}

#[test]
fn unbuffered_keeps_available_text_with_a_split_character() {
    let content = "abcéxy\n";
    let reader = BufReader::with_capacity(4, content.as_bytes());
    let mut input = InputReader::try_new(reader, true).unwrap();
    for expected in ["abc", "éxy\n"] {
        let mut chunk = vec![];
        assert!(input.read_line(&mut chunk).unwrap());
        assert_eq!(chunk, expected.as_bytes());
    }
}

#[test]
fn unbuffered_returns_partial_data() {
    use std::io::Cursor;

    let content = b"first line\npartial";
    let mut reader = InputReader::try_new(Cursor::new(&content[..]), true).unwrap();

    // First call returns first_line (buffered during new())
    let mut buffer = vec![];
    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(res.unwrap());
    assert_eq!(b"first line\n", &buffer[..]);

    // Subsequent calls use unbuffered reading
    buffer.clear();
    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(res.unwrap());
    assert_eq!(b"partial", &buffer[..]);

    // EOF
    buffer.clear();
    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(!res.unwrap());
    assert!(buffer.is_empty());
}

#[test]
fn unbuffered_returns_complete_lines() {
    use std::io::Cursor;

    let content = b"line1\nline2\n";
    let mut reader = InputReader::try_new(Cursor::new(&content[..]), true).unwrap();

    // First call returns first_line
    let mut buffer = vec![];
    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(res.unwrap());
    assert_eq!(b"line1\n", &buffer[..]);

    // Second call returns line2 (complete line with newline)
    buffer.clear();
    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(res.unwrap());
    assert_eq!(b"line2\n", &buffer[..]);

    // EOF
    buffer.clear();
    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(!res.unwrap());
    assert!(buffer.is_empty());
}

#[test]
fn unbuffered_eof_handling() {
    use std::io::Cursor;

    let content = b"only line\n";
    let mut reader = InputReader::try_new(Cursor::new(&content[..]), true).unwrap();

    // First call returns first_line
    let mut buffer = vec![];
    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(res.unwrap());
    assert_eq!(b"only line\n", &buffer[..]);

    // EOF - empty buffer returns false
    buffer.clear();
    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(!res.unwrap());
    assert!(buffer.is_empty());
}

#[test]
fn utf16_newlines_are_code_unit_aligned() {
    let cases: &[&[&[u8]]] = &[
        &[b"\xFF\xFE\x85\x0A\x00\x25\x0A\x00", b"\x7A\x00"],
        &[
            b"\xFF\xFE\x73\x00\x0A\x00",
            b"\x85\x0A\x00\x25\x0A\x00",
            b"\x7A\x00",
        ],
        &[
            b"\xFE\xFF\x4E\x0A\x00\x0A",
            b"\x25\x00\x0A\x85\x00\x0A",
            b"\x00\x7A",
        ],
    ];

    for &lines in cases {
        let content = lines.concat();
        let mut reader = InputReader::new(&content[..]);
        assert_eq!(lines[0], &reader.first_line[..]);

        for &line in lines {
            let mut buffer = vec![];
            assert!(reader.read_line(&mut buffer).unwrap());
            assert_eq!(line, &buffer[..]);
        }

        let mut buffer = vec![];
        assert!(!reader.read_line(&mut buffer).unwrap());
        assert!(buffer.is_empty());
    }
}

#[test]
fn utf16le_issue3367() {
    let content = b"\xFF\xFE\x0A\x4E\x00\x4E\x0A\x4F\x00\x52\x0A\x00\
        \x6F\x00\x20\x00\x62\x00\x61\x00\x72\x00\x0A\x00\
        \x68\x00\x65\x00\x6C\x00\x6C\x00\x6F\x00\x20\x00\x77\x00\x6F\x00\x72\x00\x6C\x00\x64\x00";
    let mut reader = InputReader::new(&content[..]);

    assert_eq!(
        b"\xFF\xFE\x0A\x4E\x00\x4E\x0A\x4F\x00\x52\x0A\x00",
        &reader.first_line[..]
    );

    let mut buffer = vec![];

    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(res.unwrap());
    assert_eq!(
        b"\xFF\xFE\x0A\x4E\x00\x4E\x0A\x4F\x00\x52\x0A\x00",
        &buffer[..]
    );

    buffer.clear();

    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(res.unwrap());
    assert_eq!(
        b"\x6F\x00\x20\x00\x62\x00\x61\x00\x72\x00\x0A\x00",
        &buffer[..]
    );

    buffer.clear();

    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(res.unwrap());
    assert_eq!(
        b"\x68\x00\x65\x00\x6C\x00\x6C\x00\x6F\x00\x20\x00\x77\x00\x6F\x00\x72\x00\x6C\x00\x64\x00",
        &buffer[..]
    );

    buffer.clear();

    let res = reader.read_line(&mut buffer);
    assert!(res.is_ok());
    assert!(!res.unwrap());
    assert!(buffer.is_empty());
}
