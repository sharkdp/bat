use std::env;
use std::ffi::OsString;
use std::fs;
use std::io::{self, ErrorKind, Write};
use std::path::{Path, PathBuf};

use bat::bat_warning;

use crate::directories::PROJECT_DIRS;

#[cfg(not(target_os = "windows"))]
const DEFAULT_SYSTEM_CONFIG_PREFIX: &str = "/etc";

#[cfg(target_os = "windows")]
const DEFAULT_SYSTEM_CONFIG_PREFIX: &str = "C:\\ProgramData";

pub fn system_config_file() -> PathBuf {
    let folder = option_env!("BAT_SYSTEM_CONFIG_PREFIX").unwrap_or(DEFAULT_SYSTEM_CONFIG_PREFIX);
    let mut path = PathBuf::from(folder);

    path.push("bat");
    path.push("config");

    path
}

pub fn config_file() -> PathBuf {
    env::var("BAT_CONFIG_PATH")
        .ok()
        .map(PathBuf::from)
        .unwrap_or_else(|| PROJECT_DIRS.config_dir().join("config"))
}

pub fn generate_config_file() -> bat::error::Result<()> {
    let config_file = config_file();
    if config_file.is_file() {
        writeln!(
            io::stdout(),
            "A config file already exists at: {}",
            config_file.to_string_lossy()
        )?;

        write!(io::stdout(), "Overwrite? (y/N): ")?;
        io::stdout().flush()?;
        let mut decision = String::new();
        io::stdin().read_line(&mut decision)?;

        if !decision.trim().eq_ignore_ascii_case("Y") {
            return Ok(());
        }
    } else {
        let config_dir = config_file.parent();
        match config_dir {
            Some(path) => fs::create_dir_all(path)?,
            None => {
                return Err(format!(
                    "Unable to write config file to: {}",
                    config_file.to_string_lossy()
                )
                .into());
            }
        }
    }

    let default_config = r#"# This is `bat`s configuration file. Each line either contains a comment or
# a command-line option that you want to pass to `bat` by default. You can
# run `bat --help` to get a list of all possible configuration options.

# Specify desired highlighting theme (e.g. "TwoDark"). Run `bat --list-themes`
# for a list of all available themes
#--theme="TwoDark"

# Enable this to use italic text on the terminal. This is not supported on all
# terminal emulators (like tmux, by default):
#--italic-text=always

# Uncomment the following line to disable automatic paging:
#--paging=never

# Uncomment the following line if you are using less version >= 551 and want to
# enable mouse scrolling support in `bat` when running inside tmux. This might
# disable text selection, unless you press shift.
#--pager="less --RAW-CONTROL-CHARS --quit-if-one-screen --mouse"

# Syntax mappings: map a certain filename pattern to a language.
#   Example 1: use the C++ syntax for Arduino .ino files
#   Example 2: Use ".gitignore"-style highlighting for ".ignore" files
#--map-syntax "*.ino:C++"
#--map-syntax ".ignore:Git Ignore"
"#;

    fs::write(&config_file, default_config).map_err(|e| {
        format!(
            "Failed to create config file at '{}': {e}",
            config_file.to_string_lossy(),
        )
    })?;

    writeln!(
        io::stdout(),
        "Success! Config file written to {}",
        config_file.to_string_lossy()
    )?;

    Ok(())
}

pub fn get_args_from_config_file() -> Result<Vec<OsString>, shell_words::ParseError> {
    let mut config = String::new();

    let system_config = system_config_file();
    let user_config = config_file();

    if let Some(c) = read_config_file(&system_config) {
        config.push_str(&c);
        config.push('\n');
    }

    // Skip the user config if it resolves to the same file as the system config,
    // which can happen when BAT_CONFIG_DIR is set to e.g. "/etc/bat". See #3589.
    if !same_file(&system_config, &user_config) {
        if let Some(c) = read_config_file(&user_config) {
            config.push_str(&c);
        }
    }

    get_args_from_str(&config)
}

fn same_file(a: &Path, b: &Path) -> bool {
    match (fs::canonicalize(a), fs::canonicalize(b)) {
        (Ok(a), Ok(b)) => a == b,
        _ => a == b,
    }
}

pub fn get_args_from_env_opts_var() -> Option<Result<Vec<OsString>, shell_words::ParseError>> {
    env::var("BAT_OPTS").ok().map(|s| get_args_from_str(&s))
}

/// Reads a config file, honoring and removing a leading byte order mark. Windows PowerShell
/// writes UTF-8 with a BOM for `Set-Content -Encoding UTF8`, and UTF-16LE with a BOM for `>`
/// and `Out-File`. Without a BOM, the file must be UTF-8.
///
/// A missing file is fine, but if the file exists and can't be used, print a warning, so that
/// it is clear why the options in it don't apply.
fn read_config_file(path: &Path) -> Option<String> {
    let content = match fs::read(path) {
        Ok(bytes) => decode_config(bytes),
        Err(e) if matches!(e.kind(), ErrorKind::NotFound | ErrorKind::NotADirectory) => {
            return None
        }
        Err(e) => Err(e.to_string()),
    };

    content
        .map_err(|reason| bat_warning!("Ignoring config file '{}': {reason}", path.display()))
        .ok()
}

fn decode_config(bytes: Vec<u8>) -> Result<String, String> {
    // `for_bom` reads the UTF-32LE BOM (FF FE 00 00) as UTF-16LE. UTF-32 is not supported,
    // so skip such a file instead of turning its NUL bytes into arguments.
    if bytes.starts_with(b"\xFF\xFE\x00\x00") {
        return Err("UTF-32 is not supported".into());
    }
    match encoding_rs::Encoding::for_bom(&bytes) {
        Some((encoding, bom_length)) => encoding
            .decode_without_bom_handling_and_without_replacement(&bytes[bom_length..])
            .map(|content| content.into_owned())
            .ok_or_else(|| format!("not valid {}", encoding.name())),
        None => String::from_utf8(bytes).map_err(|e| {
            let valid = &e.as_bytes()[..e.utf8_error().valid_up_to()];
            let line = valid.iter().filter(|&&byte| byte == b'\n').count() + 1;
            format!("not valid UTF-8 on line {line}")
        }),
    }
}

fn get_args_from_str(content: &str) -> Result<Vec<OsString>, shell_words::ParseError> {
    let args_per_line = content
        .split('\n')
        .map(|line| line.trim())
        .filter(|line| !line.is_empty())
        .filter(|line| !line.starts_with('#'))
        .map(bat::config::split_arguments)
        .collect::<Result<Vec<_>, _>>()?;

    Ok(args_per_line
        .iter()
        .flatten()
        .map(|line| line.into())
        .collect())
}

pub fn get_args_from_env_vars() -> Vec<OsString> {
    [
        ("--tabs", "BAT_TABS"),
        ("--terminal-width", "BAT_WIDTH"),
        ("--theme", bat::theme::env::BAT_THEME),
        ("--theme-dark", bat::theme::env::BAT_THEME_DARK),
        ("--theme-light", bat::theme::env::BAT_THEME_LIGHT),
        ("--pager", "BAT_PAGER"),
        ("--paging", "BAT_PAGING"),
        ("--style", "BAT_STYLE"),
    ]
    .iter()
    .filter_map(|(flag, key)| {
        let value = env::var(key).ok()?;
        // An empty value for these options is rejected by the argument parser, so treat it as unset.
        // BAT_PAGER="" deliberately disables paging and is kept.
        if value.is_empty() && matches!(*key, "BAT_TABS" | "BAT_WIDTH" | "BAT_PAGING" | "BAT_STYLE")
        {
            return None;
        }
        Some([flag.to_string(), value].join("="))
    })
    .map(|a| a.into())
    .collect()
}

#[test]
fn empty() {
    let args = get_args_from_str("").unwrap();
    assert!(args.is_empty());
}

#[test]
fn single() {
    assert_eq!(vec!["--plain"], get_args_from_str("--plain").unwrap());
}

#[test]
fn multiple() {
    assert_eq!(
        vec!["--plain", "--language=cpp"],
        get_args_from_str("--plain --language=cpp").unwrap()
    );
}

#[test]
fn quotes() {
    assert_eq!(
        vec!["--theme", "Sublime Snazzy"],
        get_args_from_str("--theme \"Sublime Snazzy\"").unwrap()
    );
}

#[cfg(windows)]
#[test]
fn windows_paths_keep_backslashes() {
    assert_eq!(
        vec![r"--pager=C:\tools\less.exe", "--paging=always"],
        get_args_from_str(r"--pager=C:\tools\less.exe --paging=always").unwrap()
    );
}

#[test]
fn multi_line() {
    let config = "
    -p
    --style numbers,changes

    --color=always
    ";
    assert_eq!(
        vec!["-p", "--style", "numbers,changes", "--color=always"],
        get_args_from_str(config).unwrap()
    );
}

#[test]
fn comments() {
    let config = "
    # plain style
    -p

    # show line numbers and Git modifications
    --style numbers,changes

    # Always show ANSI colors
    --color=always
    ";
    assert_eq!(
        vec!["-p", "--style", "numbers,changes", "--color=always"],
        get_args_from_str(config).unwrap()
    );
}

#[test]
fn same_file_identical_paths() {
    let dir = tempfile::tempdir().unwrap();
    let file = dir.path().join("config");
    fs::write(&file, "").unwrap();
    assert!(same_file(&file, &file));
}

#[test]
fn same_file_different_paths() {
    let dir = tempfile::tempdir().unwrap();
    let a = dir.path().join("a");
    let b = dir.path().join("b");
    fs::write(&a, "").unwrap();
    fs::write(&b, "").unwrap();
    assert!(!same_file(&a, &b));
}

#[test]
fn same_file_nonexistent() {
    let dir = tempfile::tempdir().unwrap();
    let a = dir.path().join("a");
    let b = dir.path().join("b");
    assert!(!same_file(&a, &b));
}

#[cfg(unix)]
#[test]
fn same_file_via_symlink() {
    let dir = tempfile::tempdir().unwrap();
    let original = dir.path().join("config");
    let link = dir.path().join("link");
    fs::write(&original, "").unwrap();
    std::os::unix::fs::symlink(&original, &link).unwrap();
    assert!(same_file(&original, &link));
}
