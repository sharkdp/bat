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
                // Together they keep the file header and the line-number gutter
                // out of `/` searches. Older less, and a user-supplied less
                // command, are left unchanged.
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

/// Lines and columns that `less --header` should keep out of searches.
///
/// `None` when the printed output has neither a file header nor a line-number
/// gutter. The git change column is not included: it is drawn only for files
/// that actually have changes, so reserving it would hide real text otherwise.
#[cfg(feature = "paging")]
pub(crate) fn less_search_header(
    style: &StyleComponents,
    term_width: usize,
) -> Option<(usize, usize)> {
    let lines = less_top_header_lines(style);
    let columns = less_gutter_columns(style, term_width);
    if lines == 0 && columns == 0 {
        None
    } else {
        Some((lines, columns))
    }
}

/// Rows printed before the first line of file content.
#[cfg(feature = "paging")]
fn less_top_header_lines(style: &StyleComponents) -> usize {
    let mut lines = 0;
    if style.grid() {
        lines += 1;
    }
    if style.header() {
        if style.header_filename() {
            lines += 1;
        }
        if style.header_filesize() {
            lines += 1;
        }
        if style.grid() {
            lines += 1;
        }
    }
    lines
}

/// Printable columns of the line-number gutter, including its trailing spaces
/// and the grid border. Matches `InteractivePrinter` when the terminal is wide
/// enough to show the panel.
#[cfg(feature = "paging")]
fn less_gutter_columns(style: &StyleComponents, term_width: usize) -> usize {
    if !style.numbers() {
        return 0;
    }

    let mut decorations = 1usize;
    let mut widths = 4usize;
    if style.grid() {
        decorations += 1;
        widths += 1;
    }
    // Same cutoff as `InteractivePrinter::new`: a panel that leaves fewer than
    // five columns for content is not drawn.
    if term_width < decorations + widths + 5 {
        return 0;
    }

    let mut columns = 4 + 1;
    if style.grid() {
        columns += 2;
    }
    columns
}

#[cfg(all(test, feature = "paging"))]
mod tests {
    use super::*;
    use crate::style::StyleComponent;

    #[test]
    fn search_header_covers_line_numbers_only() {
        let style = StyleComponents::new(&[StyleComponent::LineNumbers]);
        assert_eq!(less_search_header(&style, 80), Some((0, 5)));
    }

    #[test]
    fn search_header_covers_full_style() {
        let style = StyleComponents::new(&[
            StyleComponent::Grid,
            StyleComponent::HeaderFilename,
            StyleComponent::HeaderFilesize,
            StyleComponent::LineNumbers,
        ]);
        assert_eq!(less_search_header(&style, 80), Some((4, 7)));
    }

    #[test]
    fn search_header_is_absent_for_plain_output_and_a_narrow_terminal() {
        let plain = StyleComponents::new(&[StyleComponent::Plain]);
        assert_eq!(less_search_header(&plain, 80), None);

        // The panel is dropped on a narrow terminal, but a grid rule is still
        // printed, so only that row is excluded from searches.
        let numbers = StyleComponents::new(&[StyleComponent::LineNumbers, StyleComponent::Grid]);
        assert_eq!(less_search_header(&numbers, 8), Some((1, 0)));
    }
}
