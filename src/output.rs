use std::fmt;
use std::io;
#[cfg(feature = "paging")]
use std::process::Child;
#[cfg(feature = "paging")]
use std::thread::{spawn, JoinHandle};

use crate::error::*;
#[cfg(feature = "paging")]
use crate::less::{retrieve_less_version, LessVersion};
#[cfg(feature = "paging")]
use crate::paging::PagingMode;
#[cfg(feature = "paging")]
use crate::style::StyleComponents;
#[cfg(feature = "paging")]
use crate::wrapping::WrappingMode;

#[cfg(feature = "paging")]
pub struct BuiltinPager {
    pager: minus::Pager,
    handle: Option<JoinHandle<Result<()>>>,
}

#[cfg(feature = "paging")]
impl BuiltinPager {
    fn new() -> Self {
        let pager = minus::Pager::new();

        let mut input_register = minus::input::HashedEventRegister::default();
        minus::input::generate_default_bindings(&mut input_register);
        input_register.add_key_events(&["home"], |_, _| {
            minus::input::InputEvent::UpdateUpperMark(0)
        });
        input_register.add_key_events(&["end"], |_, _| {
            minus::input::InputEvent::UpdateUpperMark(usize::MAX)
        });
        pager
            .set_input_classifier(Box::new(input_register))
            .expect("failed to set input classifier on newly created pager");

        let handle = {
            let pager = pager.clone();
            Some(spawn(move || {
                minus::dynamic_paging(pager).map_err(Error::from)
            }))
        };
        Self { pager, handle }
    }
}

#[cfg(feature = "paging")]
impl std::fmt::Debug for BuiltinPager {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("BuiltinPager")
            //.field("pager", &self.pager) /// minus::Pager doesn't implement fmt::Debug
            .field("handle", &self.handle)
            .finish()
    }
}

#[cfg(feature = "paging")]
#[derive(Debug, PartialEq)]
enum SingleScreenAction {
    Quit,
    Nothing,
}

#[derive(Debug)]
pub enum OutputType {
    #[cfg(feature = "paging")]
    Pager(Child),
    #[cfg(feature = "paging")]
    BuiltinPager(BuiltinPager),
    Stdout(io::Stdout),
}

impl OutputType {
    #[cfg(feature = "paging")]
    pub fn from_mode(
        paging_mode: PagingMode,
        wrapping_mode: WrappingMode,
        pager: Option<&str>,
        search_header: Option<(usize, usize)>,
    ) -> Result<Self> {
        use self::PagingMode::*;
        Ok(match paging_mode {
            Always => OutputType::try_pager(
                SingleScreenAction::Nothing,
                wrapping_mode,
                pager,
                search_header,
            )?,
            QuitIfOneScreen => OutputType::try_pager(
                SingleScreenAction::Quit,
                wrapping_mode,
                pager,
                search_header,
            )?,
            _ => OutputType::stdout(),
        })
    }

    /// Try to launch the pager. Fall back to stdout in case of errors.
    #[cfg(feature = "paging")]
    fn try_pager(
        single_screen_action: SingleScreenAction,
        wrapping_mode: WrappingMode,
        pager_from_config: Option<&str>,
        search_header: Option<(usize, usize)>,
    ) -> Result<Self> {
        use crate::pager::{self, PagerKind, PagerSource};
        use std::process::{Command, Stdio};

        let pager_opt =
            pager::get_pager(pager_from_config).map_err(|_| "Could not parse pager command.")?;

        let pager = match pager_opt {
            Some(pager) => pager,
            None => return Ok(OutputType::stdout()),
        };

        if pager.kind == PagerKind::Bat {
            return Err(Error::InvalidPagerValueBat);
        }

        if pager.kind == PagerKind::Builtin {
            return Ok(OutputType::BuiltinPager(BuiltinPager::new()));
        }

        let resolved_path = match grep_cli::resolve_binary(&pager.bin) {
            Ok(path) => path,
            Err(_) => {
                crate::bat_warning!(
                    "Pager '{}' not found, outputting to stdout instead",
                    pager.bin
                );
                return Ok(OutputType::stdout());
            }
        };

        let mut p = Command::new(resolved_path);
        let args = pager.args;

        if pager.kind == PagerKind::Less {
            // less needs to be called with the '-R' option in order to properly interpret the
            // ANSI color sequences printed by bat. If someone has set PAGER="less -F", we
            // therefore need to overwrite the arguments and add '-R'.
            //
            // We only do this for PAGER (as it is not specific to 'bat'), not for BAT_PAGER
            // or bats '--pager' command line option.
            let replace_arguments_to_less = pager.source == PagerSource::EnvVarPager;
            let use_default_arguments = args.is_empty() || replace_arguments_to_less;

            let less_version = if use_default_arguments || cfg!(feature = "lessopen") {
                retrieve_less_version(&pager.bin)
            } else {
                None
            };

            if use_default_arguments {
                p.arg("-R"); // Short version of --RAW-CONTROL-CHARS for maximum compatibility
                if single_screen_action == SingleScreenAction::Quit {
                    p.arg("-F"); // Short version of --quit-if-one-screen for compatibility
                }

                if wrapping_mode == WrappingMode::NoWrapping(true) {
                    p.arg("-S"); // Short version of --chop-long-lines for compatibility
                }

                // Ensures that 'less' quits together with 'bat'
                // The BusyBox version of less does not support -K
                if less_version != Some(LessVersion::BusyBox) {
                    p.arg("-K"); // Short version of '--quit-on-intr'
                }

                // Passing '--no-init' fixes a bug with '--quit-if-one-screen' in older
                // versions of 'less'. Unfortunately, it also breaks mouse-wheel support.
                //
                // See: http://www.greenwoodsoftware.com/less/news.530.html
                //
                // For newer versions (530 or 558 on Windows), we omit '--no-init' as it
                // is not needed anymore.
                if single_screen_action == SingleScreenAction::Quit {
                    match less_version {
                        None => {
                            p.arg("--no-init");
                        }
                        Some(LessVersion::Less(version))
                            if (version < 530 || (cfg!(windows) && version < 558)) =>
                        {
                            p.arg("--no-init");
                        }
                        _ => {}
                    }
                }

                // less 608 added --header and 632 added --no-search-headers.
                // Together they keep the line-number gutter, and a single
                // file's header, out of `/` searches. Older less, and a
                // user-supplied less command, are left unchanged.
                if let Some(LessVersion::Less(version)) = less_version {
                    if version >= 632 {
                        if let Some((lines, columns)) = search_header {
                            p.arg(format!("--header={lines},{columns}"));
                            p.arg("--no-search-headers");
                        }
                    }
                }
            } else {
                p.args(args);
            }
            p.env("LESSCHARSET", "UTF-8");

            #[cfg(feature = "lessopen")]
            // Ensures that 'less' does not preprocess input again if '$LESSOPEN' is set.
            // The BusyBox version of less supports neither '$LESSOPEN' nor this option.
            if less_version != Some(LessVersion::BusyBox) {
                p.arg("--no-lessopen");
            }
        } else {
            p.args(args);
        };

        Ok(p.stdin(Stdio::piped())
            .spawn()
            .map(OutputType::Pager)
            .unwrap_or_else(|_| {
                crate::bat_warning!(
                    "Pager '{}' not found, outputting to stdout instead",
                    &pager.bin
                );
                OutputType::stdout()
            }))
    }

    pub(crate) fn stdout() -> Self {
        OutputType::Stdout(io::stdout())
    }

    #[cfg(feature = "paging")]
    pub(crate) fn is_pager(&self) -> bool {
        matches!(self, OutputType::Pager(_) | OutputType::BuiltinPager(_))
    }

    #[cfg(not(feature = "paging"))]
    pub(crate) fn is_pager(&self) -> bool {
        false
    }

    pub fn handle<'a>(&'a mut self) -> Result<OutputHandle<'a>> {
        Ok(match *self {
            #[cfg(feature = "paging")]
            OutputType::Pager(ref mut command) => OutputHandle::IoWrite(
                command
                    .stdin
                    .as_mut()
                    .ok_or("Could not open stdin for pager")?,
            ),
            #[cfg(feature = "paging")]
            OutputType::BuiltinPager(ref mut pager) => OutputHandle::FmtWrite(&mut pager.pager),
            OutputType::Stdout(ref mut handle) => OutputHandle::IoWrite(handle),
        })
    }
}

#[cfg(feature = "paging")]
impl Drop for OutputType {
    fn drop(&mut self) {
        match *self {
            OutputType::Pager(ref mut command) => {
                let _ = command.wait();
            }
            OutputType::BuiltinPager(ref mut pager) => {
                if let Some(handle) = pager.handle.take() {
                    let _ = handle.join();
                }
            }
            OutputType::Stdout(_) => (),
        }
    }
}

pub enum OutputHandle<'a> {
    IoWrite(&'a mut dyn io::Write),
    FmtWrite(&'a mut dyn fmt::Write),
}

impl OutputHandle<'_> {
    pub fn write_fmt(&mut self, args: fmt::Arguments<'_>) -> Result<()> {
        match self {
            Self::IoWrite(handle) => handle.write_fmt(args).map_err(Into::into),
            Self::FmtWrite(handle) => handle.write_fmt(args).map_err(Into::into),
        }
    }

    pub fn flush(&mut self) -> Result<()> {
        match self {
            Self::IoWrite(handle) => handle.flush().map_err(Into::into),
            Self::FmtWrite(_) => Ok(()),
        }
    }
}

/// The one file whose header rows may be pinned, when `bat` was given a single input.
#[cfg(feature = "paging")]
pub(crate) struct LessHeaderFile<'a> {
    pub title: &'a str,
    pub kind: Option<&'a str>,
    pub size: Option<u64>,
}

/// Lines and columns that `less --header` should keep out of searches.
///
/// `None` when the printed output has neither a file header nor a line-number
/// gutter. `lines` is non-zero only for a single input whose header height can
/// be counted exactly. `less` pins those lines for the whole session, and every
/// file is written to one `less`, so multiple inputs always use `lines == 0`.
#[cfg(feature = "paging")]
pub(crate) fn less_search_header(
    style: &StyleComponents,
    term_width: usize,
    colored: bool,
    quiet_empty: bool,
    single_file: Option<LessHeaderFile<'_>>,
) -> Option<(usize, usize)> {
    let lines = less_header_lines(style, term_width, colored, quiet_empty, single_file);
    let columns = less_gutter_columns(style, term_width);
    if lines == 0 && columns == 0 {
        None
    } else {
        Some((lines, columns))
    }
}

/// Rows before the first line of file content, or 0 when that height is not safe to pin.
#[cfg(feature = "paging")]
fn less_header_lines(
    style: &StyleComponents,
    term_width: usize,
    colored: bool,
    quiet_empty: bool,
    single_file: Option<LessHeaderFile<'_>>,
) -> usize {
    let Some(file) = single_file else {
        return 0;
    };

    // `--quiet-empty` prints nothing for an empty input. An unknown size may
    // still be empty, so do not pin rows that might not exist.
    if quiet_empty && file.size.is_none_or(|size| size == 0) {
        return 0;
    }

    if !style.header() {
        // A non-empty file with a grid prints one rule. Without a grid, text
        // prints nothing here and a binary file may print a one-line warning;
        // that is not known until the file is read, so leave L at 0.
        if style.grid() && file.size.is_some_and(|size| size > 0) {
            return 1;
        }
        return 0;
    }

    let content_widths = header_content_widths(style, term_width);
    let filename_rows = if style.header_filename() {
        let texts: Vec<String> = filename_modes(file.size)
            .iter()
            .map(|mode| filename_header(file.kind, file.title, mode, colored))
            .collect();
        let Some(rows) = agreed_rows(&texts, &content_widths) else {
            return 0;
        };
        rows
    } else {
        0
    };
    let filesize_rows = if style.header_filesize() {
        let Some(rows) = agreed_rows(&[filesize_header(file.size, colored)], &content_widths)
        else {
            return 0;
        };
        rows
    } else {
        0
    };

    let mut lines = filename_rows + filesize_rows;
    if style.grid() {
        // The rule above the header text and the rule that closes it.
        lines += 2;
    }
    lines
}

/// Printable columns of the line-number gutter, including its trailing space
/// and the grid border.
///
/// Line numbers use a minimum width of 4 (`{n:4}`). A file with 10000 or more
/// lines prints a wider number, and those extra digits stay searchable. The
/// line count is not known before the file is streamed, so the frozen width
/// stays 4.
///
/// The git change column is not included. It is drawn only for a file that
/// actually has changes, and one `less` process cannot use a different column
/// count per file. On a dirty file the marker is inserted before the grid
/// border, so that border stays searchable.
#[cfg(feature = "paging")]
fn less_gutter_columns(style: &StyleComponents, term_width: usize) -> usize {
    let panel = panel_width(style, term_width, false);
    if panel == 0 {
        return 0;
    }

    let mut columns = panel;
    if style.grid() {
        columns += 2;
    }
    columns
}

/// `InteractivePrinter`'s panel width, before the grid border is added.
/// `with_changes` is the wider panel used only when the file has git changes.
#[cfg(feature = "paging")]
fn panel_width(style: &StyleComponents, term_width: usize, with_changes: bool) -> usize {
    let mut count = 0usize;
    let mut width_sum = 0usize;
    if style.numbers() {
        count += 1;
        width_sum += 4;
    }
    if with_changes {
        count += 1;
        width_sum += 1;
    }
    if count == 0 {
        return 0;
    }

    let panel = count + width_sum;
    let mut shown_count = count;
    let mut shown_widths = width_sum;
    if style.grid() {
        shown_count += 1;
        shown_widths += 1;
    }
    // Same cutoff as `InteractivePrinter::new`: a panel that leaves fewer than
    // five columns for content is not drawn.
    if term_width < shown_count + shown_widths + 5 {
        0
    } else {
        panel
    }
}

/// Content widths the header text may be wrapped to.
///
/// A dirty file's gutter is two columns wider, which can wrap the filename
/// onto an extra row. When those widths disagree, the caller pins no rows.
#[cfg(feature = "paging")]
fn header_content_widths(style: &StyleComponents, term_width: usize) -> Vec<usize> {
    let mut panels = vec![panel_width(style, term_width, false)];
    #[cfg(feature = "git")]
    if style.changes() {
        panels.push(panel_width(style, term_width, true));
    }
    panels.sort_unstable();
    panels.dedup();
    panels
        .into_iter()
        .map(|panel| {
            let indent = if style.grid() && panel > 0 {
                panel + 2
            } else {
                panel
            };
            term_width.saturating_sub(indent)
        })
        .collect()
}

/// How `print_header_multiline_component` splits one header component.
/// `None` when the width is zero: the printer would not make progress.
#[cfg(feature = "paging")]
fn header_component_rows(content: &str, content_width: usize) -> Option<usize> {
    if content_width == 0 {
        return None;
    }
    if content.chars().count() <= content_width {
        return Some(1);
    }
    let graphemes = unicode_segmentation::UnicodeSegmentation::graphemes(content, true).count();
    Some(graphemes.div_ceil(content_width))
}

/// `Some(rows)` when every text wraps to the same number of rows at every width.
#[cfg(feature = "paging")]
fn agreed_rows(texts: &[String], content_widths: &[usize]) -> Option<usize> {
    let mut agreed = None;
    for text in texts {
        for &content_width in content_widths {
            let rows = header_component_rows(text, content_width)?;
            match agreed {
                None => agreed = Some(rows),
                Some(previous) if previous != rows => return None,
                Some(_) => {}
            }
        }
    }
    agreed
}

/// Suffixes `print_header` may append once the file has been inspected.
///
/// A non-zero size cannot be empty. Size 0 is not proof of an empty read:
/// `/proc`, `/sys`, and fifos report size 0 and still have content, which is
/// printed with no suffix. Those inputs use the same candidates as an unknown
/// size, including both no suffix and `<EMPTY>`.
#[cfg(feature = "paging")]
fn filename_modes(size: Option<u64>) -> &'static [&'static str] {
    if size.is_some_and(|size| size > 0) {
        &["", "   <BINARY>", "   <UTF-16LE>", "   <UTF-16BE>"]
    } else {
        &[
            "",
            "   <BINARY>",
            "   <UTF-16LE>",
            "   <UTF-16BE>",
            "   <EMPTY>",
        ]
    }
}

#[cfg(feature = "paging")]
fn filename_header(kind: Option<&str>, title: &str, mode: &str, colored: bool) -> String {
    use crate::preprocessor::sanitize_for_terminal;

    let painted = paint_header_value(&sanitize_for_terminal(title), colored);
    match kind {
        Some(kind) => format!("{}: {painted}{mode}", sanitize_for_terminal(kind)),
        None => format!("{painted}{mode}"),
    }
}

#[cfg(feature = "paging")]
fn filesize_header(size: Option<u64>, colored: bool) -> String {
    let bsize = size
        .map(|s| format!("{}", bytesize::ByteSize(s)))
        .unwrap_or_else(|| "-".to_string());
    format!("Size: {}", paint_header_value(&bsize, colored))
}

#[cfg(feature = "paging")]
fn paint_header_value(text: &str, colored: bool) -> String {
    if colored {
        nu_ansi_term::Style::new().bold().paint(text).to_string()
    } else {
        text.to_string()
    }
}

#[cfg(all(test, feature = "paging"))]
mod tests {
    use super::*;
    use crate::style::StyleComponent;

    fn short_file() -> LessHeaderFile<'static> {
        LessHeaderFile {
            title: "test.txt",
            kind: Some("File"),
            size: Some(12),
        }
    }

    fn header(
        style: &StyleComponents,
        term_width: usize,
        file: Option<LessHeaderFile<'_>>,
    ) -> Option<(usize, usize)> {
        less_search_header(style, term_width, false, false, file)
    }

    #[test]
    fn search_header_covers_line_numbers_only() {
        let style = StyleComponents::new(&[StyleComponent::LineNumbers]);
        assert_eq!(header(&style, 80, Some(short_file())), Some((0, 5)));
    }

    #[test]
    fn search_header_covers_full_style() {
        let style = StyleComponents::new(&[
            StyleComponent::Grid,
            StyleComponent::HeaderFilename,
            StyleComponent::HeaderFilesize,
            StyleComponent::LineNumbers,
        ]);
        assert_eq!(header(&style, 80, Some(short_file())), Some((4, 7)));
    }

    #[test]
    fn search_header_does_not_pin_rows_for_multiple_inputs() {
        let style = StyleComponents::new(&[
            StyleComponent::Grid,
            StyleComponent::HeaderFilename,
            StyleComponent::HeaderFilesize,
            StyleComponent::LineNumbers,
        ]);
        assert_eq!(header(&style, 80, None), Some((0, 7)));
    }

    #[test]
    fn search_header_counts_a_wrapped_filename_when_every_variant_agrees() {
        // Width 40, grid gutter indent 7 (or 9 if the git column is shown).
        // "File: " plus 40 letters is 46 columns, and the longest content-type
        // suffix still fits in the same two rows at both indents.
        let style = StyleComponents::new(&[
            #[cfg(feature = "git")]
            StyleComponent::Changes,
            StyleComponent::Grid,
            StyleComponent::HeaderFilename,
            StyleComponent::HeaderFilesize,
            StyleComponent::LineNumbers,
        ]);
        let title = "n".repeat(40);
        let file = LessHeaderFile {
            title: &title,
            kind: Some("File"),
            size: Some(6),
        };
        // Grid, two filename rows, one size row, closing grid. Columns omit git.
        assert_eq!(header(&style, 40, Some(file)), Some((5, 7)));
    }

    #[test]
    fn search_header_does_not_pin_rows_when_the_filename_wrap_is_ambiguous() {
        // "File: " plus 27 letters is exactly the clean content width, so a
        // content-type suffix or the wider git gutter adds another row.
        let style = StyleComponents::new(&[
            StyleComponent::Grid,
            StyleComponent::HeaderFilename,
            StyleComponent::HeaderFilesize,
            StyleComponent::LineNumbers,
        ]);
        let title = "n".repeat(27);
        let file = LessHeaderFile {
            title: &title,
            kind: Some("File"),
            size: Some(6),
        };
        assert_eq!(header(&style, 40, Some(file)), Some((0, 7)));
    }

    #[test]
    fn search_header_does_not_pin_rows_when_only_the_empty_suffix_wraps() {
        // Stat size 0 is not an empty read. "File: " plus 25 letters is one
        // row, but appending "   <EMPTY>" wraps, so the variants disagree.
        let style = StyleComponents::new(&[
            StyleComponent::Grid,
            StyleComponent::HeaderFilename,
            StyleComponent::HeaderFilesize,
            StyleComponent::LineNumbers,
        ]);
        let title = "n".repeat(25);
        let file = LessHeaderFile {
            title: &title,
            kind: Some("File"),
            size: Some(0),
        };
        assert_eq!(header(&style, 40, Some(file)), Some((0, 7)));
    }

    #[test]
    fn search_header_is_absent_for_plain_output_and_a_narrow_terminal() {
        let plain = StyleComponents::new(&[StyleComponent::Plain]);
        assert_eq!(header(&plain, 80, Some(short_file())), None);

        // The panel is dropped on a narrow terminal, but a grid rule is still
        // printed, so only that row is excluded from searches.
        let numbers = StyleComponents::new(&[StyleComponent::LineNumbers, StyleComponent::Grid]);
        assert_eq!(header(&numbers, 8, Some(short_file())), Some((1, 0)));
    }
}
