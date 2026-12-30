use std::io::Write;
use thiserror::Error;

#[derive(Error, Debug)]
#[non_exhaustive]
pub enum Error {
    #[error(transparent)]
    Io(#[from] ::std::io::Error),
    #[error(transparent)]
    Fmt(#[from] ::std::fmt::Error),
    #[error(transparent)]
    SyntectError(#[from] ::syntect::Error),
    #[error(transparent)]
    SyntectLoadingError(#[from] ::syntect::LoadingError),
    #[error(transparent)]
    ParseIntError(#[from] ::std::num::ParseIntError),
    #[error(transparent)]
    GlobParsingError(#[from] ::globset::Error),
    #[error(transparent)]
    SerdeYamlError(#[from] ::serde_yaml_ng::Error),
    #[error("unable to detect syntax for {0}")]
    UndetectedSyntax(String),
    #[error("unknown syntax: '{0}'")]
    UnknownSyntax(String),
    #[error("Unknown style '{0}'")]
    UnknownStyle(String),
    #[error("Use of bat as a pager is disallowed in order to avoid infinite recursion problems")]
    InvalidPagerValueBat,
    #[error("{0}")]
    Msg(String),
    #[cfg(feature = "paging")]
    #[error(transparent)]
    MinusError(#[from] ::minus::MinusError),
    #[cfg(feature = "lessopen")]
    #[error(transparent)]
    VarError(#[from] ::std::env::VarError),
    #[cfg(feature = "lessopen")]
    #[error(transparent)]
    CommandParseError(#[from] ::shell_words::ParseError),
}

impl From<&'static str> for Error {
    fn from(s: &'static str) -> Self {
        Error::Msg(s.to_owned())
    }
}

impl From<String> for Error {
    fn from(s: String) -> Self {
        Error::Msg(s)
    }
}

pub type Result<T> = std::result::Result<T, Error>;

/// Paint a `[bat error]`/`[bat warning]` style prefix, unless stderr is not a
/// terminal or the user asked for no colors by setting the `NO_COLOR`
/// environment variable.
#[doc(hidden)]
pub fn paint_prefix(color: nu_ansi_term::Color, prefix: &str) -> String {
    if std::env::var_os("NO_COLOR").is_some_and(|x| !x.is_empty()) || !stderr_is_interactive() {
        prefix.to_owned()
    } else {
        color.paint(prefix).to_string()
    }
}

/// True if stderr is attached to an interactive terminal. Like the check for
/// stdout in the application, this also recognizes mintty/MSYS2 and Cygwin
/// pseudo-terminals on Windows.
fn stderr_is_interactive() -> bool {
    use std::io::IsTerminal;
    std::io::stderr().is_terminal() || console::Term::stderr().features().is_msys_tty()
}

pub fn default_error_handler(error: &Error, output: &mut dyn Write) {
    use nu_ansi_term::Color::Red;

    match error {
        Error::Io(ref io_error) if io_error.kind() == ::std::io::ErrorKind::BrokenPipe => {
            ::std::process::exit(0);
        }
        Error::SerdeYamlError(_) => {
            writeln!(
                output,
                "{}: Error while parsing metadata.yaml file: {error}",
                paint_prefix(Red, "[bat error]"),
            )
            .ok();
        }
        _ => {
            writeln!(
                &mut std::io::stderr().lock(),
                "{}: {error}",
                paint_prefix(Red, "[bat error]"),
            )
            .ok();
        }
    };
}
