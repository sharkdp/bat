use assert_cmd::assert::OutputAssertExt;
use predicates::boolean::PredicateBooleanExt;
use predicates::{prelude::predicate, str::PredicateStrExt};
use serial_test::serial;
use std::fs::File;
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::process::Stdio;
use std::str::from_utf8;
use tempfile::tempdir;

#[cfg(unix)]
mod unix {
    pub use std::thread;
    pub use std::time::{Duration, Instant};

    pub use nix::pty::{openpty, OpenptyResult};
    pub use wait_timeout::ChildExt;

    pub const SAFE_CHILD_PROCESS_CREATION_TIME: Duration = Duration::from_millis(100);
    pub const CHILD_WAIT_TIMEOUT: Duration = Duration::from_secs(15);

    use super::{io, File};

    /// Reads PTY output until it goes quiet, retrying on EINTR (seen on macOS CI).
    pub fn read_pty_output(master: &mut File) -> Vec<u8> {
        use nix::errno::Errno;
        use nix::poll::{poll, PollFd, PollFlags};
        use std::io::Read;
        use std::os::fd::AsFd;

        let mut stdout = Vec::new();
        loop {
            let mut fds = [PollFd::new(master.as_fd(), PollFlags::POLLIN)];
            match poll(&mut fds, 100u16) {
                Ok(0) => break,
                Ok(_) => {}
                Err(Errno::EINTR) => continue,
                Err(e) => panic!("poll failed: {e}"),
            }
            let mut buffer = [0; 1024];
            match master.read(&mut buffer) {
                Ok(0) => break,
                Ok(count) => stdout.extend_from_slice(&buffer[..count]),
                Err(e) if e.kind() == io::ErrorKind::Interrupted => continue,
                Err(e) => panic!("read failed: {e}"),
            }
        }
        stdout
    }
}
#[cfg(unix)]
use unix::*;

mod utils;
use utils::command::{bat, bat_raw_command, bat_raw_command_with_config, bat_with_config};

use utils::mocked_pagers;

const EXAMPLES_DIR: &str = "tests/examples";

fn get_config() -> &'static str {
    if cfg!(windows) {
        "bat-windows.conf"
    } else {
        "bat.conf"
    }
}

#[test]
fn basic() {
    bat()
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n")
        .stderr("");
}

#[test]
fn stdin() {
    bat()
        .write_stdin("foo\nbar\n")
        .assert()
        .success()
        .stdout("foo\nbar\n");
}

/// Runs `bat` with `args` while its stdout is a pipe whose read end has
/// already been closed, so the very first write fails with `BrokenPipe`
/// (EPIPE on Unix, `ERROR_NO_DATA` on Windows).
fn assert_quiet_exit_when_stdout_is_closed(command: &mut std::process::Command, args: &[&str]) {
    use std::process::Stdio;

    let (pipe_reader, pipe_writer) = std::io::pipe().expect("could not create a pipe");
    drop(pipe_reader);

    let output = command
        .args(args)
        .stdin(Stdio::null())
        .stdout(pipe_writer)
        .stderr(Stdio::piped())
        .spawn()
        .and_then(|child| child.wait_with_output())
        .expect("could not run bat");

    assert!(
        output.status.success(),
        "bat {args:?} should exit quietly when stdout is closed, status: {}, stderr: {}",
        output.status,
        String::from_utf8_lossy(&output.stderr),
    );
    assert!(
        output.stderr.is_empty(),
        "bat {args:?} should not print to stderr when stdout is closed, stderr: {}",
        String::from_utf8_lossy(&output.stderr),
    );
}

#[test]
fn auxiliary_output_does_not_panic_on_closed_stdout() {
    // Auxiliary outputs used to be written via `println!`, which panics when
    // the reader of a piped stdout is already gone (e.g. `bat --config-file |
    // head -n 0`). The main output path has exited quietly on `BrokenPipe`
    // since #232; auxiliary outputs should behave the same way.
    assert_quiet_exit_when_stdout_is_closed(&mut bat_raw_command(), &["--config-file"]);
    assert_quiet_exit_when_stdout_is_closed(&mut bat_raw_command(), &["--diagnostic"]);

    // The `cache` subcommand is only enabled when the working directory does
    // not contain a file named `cache` (see `cache_clear`), and it conflicts
    // with top-level flags like `--no-config`. Run it from a temporary
    // directory that doubles as `BAT_CACHE_PATH`, leaving the real cache alone.
    let temp_dir = tempdir().expect("could not create a temporary directory");
    let mut command = bat_raw_command_with_config();
    command
        .current_dir(temp_dir.path())
        .env("BAT_CONFIG_PATH", temp_dir.path().join("config"))
        .env("BAT_CACHE_PATH", temp_dir.path());
    assert_quiet_exit_when_stdout_is_closed(&mut command, &["cache", "--clear"]);
}

#[cfg(feature = "application")]
#[test]
fn completion_does_not_panic_on_closed_stdout() {
    for shell in ["bash", "fish", "ps1", "zsh"] {
        assert_quiet_exit_when_stdout_is_closed(&mut bat_raw_command(), &["--completion", shell]);
    }
}

#[test]
fn cache_help_does_not_panic_on_closed_stdout() {
    // `bat cache` without arguments prints the subcommand's help.
    let temp_dir = tempdir().expect("could not create a temporary directory");
    let mut command = bat_raw_command_with_config();
    command
        .current_dir(temp_dir.path())
        .env("BAT_CONFIG_PATH", temp_dir.path().join("config"))
        .env("BAT_CACHE_PATH", temp_dir.path());
    assert_quiet_exit_when_stdout_is_closed(&mut command, &["cache"]);
}

#[test]
fn unknown_map_syntax_is_rejected_without_highlighting() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    std::fs::write(tmp_dir.path().join("input.foo"), "x = 1\n").expect("can write temporary file");

    bat()
        .current_dir(tmp_dir.path())
        .args([
            "--color=never",
            "--map-syntax=*.foo:InvalidSyntax",
            "input.foo",
        ])
        .assert()
        .code(1)
        .stdout("")
        .stderr(predicate::str::contains("unknown syntax: 'InvalidSyntax'"));
}

#[test]
fn known_map_syntax_still_applies() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    std::fs::write(tmp_dir.path().join("input.foo"), "x = 1\n").expect("can write temporary file");

    bat()
        .current_dir(tmp_dir.path())
        .args(["--color=never", "--map-syntax=*.foo:TOML", "input.foo"])
        .assert()
        .success()
        .stdout("x = 1\n");
}

#[test]
fn piped_output_rejects_unknown_language() {
    bat()
        .arg("--language=InvalidSyntax")
        .write_stdin("foo\n")
        .assert()
        .code(1)
        .stdout("")
        .stderr(predicate::str::contains("unknown syntax: 'InvalidSyntax'"));
}

#[test]
fn piped_output_rejects_unknown_language_with_empty_input() {
    bat()
        .arg("--language=InvalidSyntax")
        .write_stdin("")
        .assert()
        .code(1)
        .stdout("")
        .stderr(predicate::str::contains("unknown syntax: 'InvalidSyntax'"));
}

#[test]
fn piped_output_with_language_preserves_input() {
    let input = "fn main() {\r\n\tprintln!(\"hello\");\r\n}\n";
    for language in ["Rust", "rust", "rs"] {
        bat()
            .args(["--language", language])
            .write_stdin(input)
            .assert()
            .success()
            .stdout(input)
            .stderr("");
    }
}

#[test]
#[cfg(feature = "build-assets")]
fn piped_output_without_language_does_not_load_syntaxes() {
    let cache_dir = tempdir().expect("can create temporary directory");
    bat_with_config()
        .current_dir(Path::new(EXAMPLES_DIR).join("cache_source"))
        .args(["cache", "--build", "--source", ".", "--target"])
        .arg(cache_dir.path())
        .assert()
        .success();
    std::fs::write(cache_dir.path().join("syntaxes.bin"), [])
        .expect("can overwrite temporary syntax cache");

    bat()
        .env("BAT_CACHE_PATH", cache_dir.path())
        .write_stdin("foo\r\nbar\n")
        .assert()
        .success()
        .stdout("foo\r\nbar\n")
        .stderr("");

    bat()
        .env("BAT_CACHE_PATH", cache_dir.path())
        .args(["--color=always", "--language=Rust"])
        .write_stdin("fn main() {}\n")
        .assert()
        .failure()
        .stderr(predicate::str::contains(
            "Could not parse cached syntax set",
        ));
}

#[test]
fn concatenate() {
    bat()
        .arg("test.txt")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\nhello world\n");
}

#[test]
fn concatenate_stdin() {
    bat()
        .arg("test.txt")
        .arg("-")
        .arg("test.txt")
        .write_stdin("stdin\n")
        .assert()
        .success()
        .stdout("hello world\nstdin\nhello world\n");
}

#[test]
fn concatenate_empty_first() {
    bat()
        .arg("empty.txt")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n");
}

#[test]
fn concatenate_empty_last() {
    bat()
        .arg("test.txt")
        .arg("empty.txt")
        .assert()
        .success()
        .stdout("hello world\n");
}

#[test]
fn concatenate_empty_both() {
    bat()
        .arg("empty.txt")
        .arg("empty.txt")
        .assert()
        .success()
        .stdout("");
}

#[test]
fn concatenate_empty_between() {
    bat()
        .arg("test.txt")
        .arg("empty.txt")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\nhello world\n");
}

#[test]
fn concatenate_empty_first_and_last() {
    bat()
        .arg("empty.txt")
        .arg("test.txt")
        .arg("empty.txt")
        .assert()
        .success()
        .stdout("hello world\n");
}

#[test]
fn concatenate_single_line() {
    bat()
        .arg("single-line.txt")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout("Single LineSingle Line");
}

#[test]
fn concatenate_single_line_empty() {
    bat()
        .arg("single-line.txt")
        .arg("empty.txt")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout("Single LineSingle Line");
}

#[test]
fn line_numbers() {
    bat()
        .arg("multiline.txt")
        .arg("--style=numbers")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout("   1 line 1\n   2 line 2\n   3 line 3\n   4 line 4\n   5 line 5\n   6 line 6\n   7 line 7\n   8 line 8\n   9 line 9\n  10 line 10\n");
}

// Test that -n on command line shows line numbers even when piping (similar to `cat -n`)
#[test]
fn line_numbers_from_cli_in_loop_through_mode() {
    bat()
        .arg("multiline.txt")
        .arg("-n")
        .assert()
        .success()
        .stdout("   1 line 1\n   2 line 2\n   3 line 3\n   4 line 4\n   5 line 5\n   6 line 6\n   7 line 7\n   8 line 8\n   9 line 9\n  10 line 10\n");
}

#[test]
fn style_from_env_var_ignored_and_line_numbers_from_cli_in_loop_through_mode() {
    bat()
        .env("BAT_STYLE", "full")
        .arg("multiline.txt")
        .arg("-n")
        .arg("--decorations=auto")
        .assert()
        .success()
        .stdout("   1 line 1\n   2 line 2\n   3 line 3\n   4 line 4\n   5 line 5\n   6 line 6\n   7 line 7\n   8 line 8\n   9 line 9\n  10 line 10\n");
}

#[test]
fn numbers_ignored_from_cli_when_followed_by_plain_in_loop_through_mode() {
    bat()
        .arg("multiline.txt")
        .arg("-np")
        .arg("--decorations=auto")
        .assert()
        .success()
        .stdout(
            "line 1\nline 2\nline 3\nline 4\nline 5\nline 6\nline 7\nline 8\nline 9\nline 10\n",
        );
}

#[test]
fn numbers_honored_from_cli_when_preceeded_by_plain_in_loop_through_mode() {
    bat()
        .arg("multiline.txt")
        .arg("-pn")
        .arg("--decorations=auto")
        .assert()
        .success()
        .stdout("   1 line 1\n   2 line 2\n   3 line 3\n   4 line 4\n   5 line 5\n   6 line 6\n   7 line 7\n   8 line 8\n   9 line 9\n  10 line 10\n");
}

#[test]
fn repeated_combined_flags_use_last_number_or_plain_flag() {
    bat()
        .arg("multiline.txt")
        .arg("-npn")
        .arg("--decorations=auto")
        .assert()
        .success()
        .stdout("   1 line 1\n   2 line 2\n   3 line 3\n   4 line 4\n   5 line 5\n   6 line 6\n   7 line 7\n   8 line 8\n   9 line 9\n  10 line 10\n");

    bat()
        .arg("multiline.txt")
        .arg("-pnp")
        .arg("--decorations=auto")
        .assert()
        .success()
        .stdout(
            "line 1\nline 2\nline 3\nline 4\nline 5\nline 6\nline 7\nline 8\nline 9\nline 10\n",
        );

    bat()
        .arg("empty_lines.txt")
        .arg("-pbp")
        .arg("--decorations=auto")
        .assert()
        .success()
        .stdout("line 1\n\n\n\nline 5\n\n\n\n\n\n\n\n\n\n\n\n\n\n\nline 20\nline 21\n\n\nline 24\n\nline 26\n\n\n\nline 30\n");

    bat()
        .arg("empty_lines.txt")
        .arg("-bpb")
        .arg("--decorations=auto")
        .assert()
        .success()
        .stdout("   1 line 1\n     \n     \n     \n   2 line 5\n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n   3 line 20\n   4 line 21\n     \n     \n   5 line 24\n     \n   6 line 26\n     \n     \n     \n   7 line 30\n");
}

#[test]
fn option_terminator_keeps_filename_from_number_flags() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    std::fs::write(tmp_dir.path().join("-b"), "hello\nworld\n").expect("can write temporary file");

    bat()
        .current_dir(tmp_dir.path())
        .args(["--", "-b"])
        .assert()
        .success()
        .stdout("hello\nworld\n");
}

#[test]
fn attached_short_option_values_are_not_treated_as_flags() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    std::fs::write(tmp_dir.path().join("input.txt"), "hello\nworld\n")
        .expect("can write temporary file");

    bat()
        .current_dir(tmp_dir.path())
        // Use a valid syntax token containing both 'b' and 'n'.
        .args(["-lcrontab", "input.txt"])
        .assert()
        .success()
        .stdout("hello\nworld\n");
}

#[test]
fn number_nonblank_style() {
    bat()
        .arg("empty_lines.txt")
        .arg("-b")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout("   1 line 1\n     \n     \n     \n   2 line 5\n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n   3 line 20\n   4 line 21\n     \n     \n   5 line 24\n     \n   6 line 26\n     \n     \n     \n   7 line 30\n");
}

#[test]
fn number_nonblank_utf16() {
    for little_endian in [true, false] {
        for newline in ["\n", "\r\n"] {
            for (text, expected) in [
                ("alpha\n\nbeta\n", "   1 alpha\n     \n   2 beta\n"),
                ("\nalpha\n\n", "     \n   1 alpha\n     \n"),
                (
                    "alpha\n\n \n\t\nbeta\n",
                    "   1 alpha\n     \n   2  \n   3     \n   4 beta\n",
                ),
            ] {
                let text = text.replace('\n', newline);
                let mut bytes = if little_endian {
                    vec![0xff, 0xfe]
                } else {
                    vec![0xfe, 0xff]
                };
                for unit in text.encode_utf16() {
                    bytes.extend_from_slice(&if little_endian {
                        unit.to_le_bytes()
                    } else {
                        unit.to_be_bytes()
                    });
                }
                bat()
                    .args([
                        "-b",
                        "--decorations=always",
                        "--color=never",
                        "--paging=never",
                    ])
                    .write_stdin(bytes)
                    .assert()
                    .success()
                    .stdout(expected.replace('\n', newline));
            }
        }
    }
}

#[test]
fn number_nonblank_from_cli_in_loop_through_mode() {
    bat()
        .arg("empty_lines.txt")
        .arg("-b")
        .assert()
        .success()
        .stdout("   1 line 1\n     \n     \n     \n   2 line 5\n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n   3 line 20\n   4 line 21\n     \n     \n   5 line 24\n     \n   6 line 26\n     \n     \n     \n   7 line 30\n");
}

#[test]
fn number_nonblank_takes_precedence_over_number() {
    // -bn should behave like -b
    bat()
        .arg("empty_lines.txt")
        .arg("-bn")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout("   1 line 1\n     \n     \n     \n   2 line 5\n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n   3 line 20\n   4 line 21\n     \n     \n   5 line 24\n     \n   6 line 26\n     \n     \n     \n   7 line 30\n");

    // -nb should also behave like -b
    bat()
        .arg("empty_lines.txt")
        .arg("-nb")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout("   1 line 1\n     \n     \n     \n   2 line 5\n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n     \n   3 line 20\n   4 line 21\n     \n     \n   5 line 24\n     \n   6 line 26\n     \n     \n     \n   7 line 30\n");
}

#[test]
fn number_nonblank_ignored_when_followed_by_plain() {
    bat()
        .arg("empty_lines.txt")
        .arg("-bp")
        .arg("--decorations=auto")
        .assert()
        .success()
        .stdout("line 1\n\n\n\nline 5\n\n\n\n\n\n\n\n\n\n\n\n\n\n\nline 20\nline 21\n\n\nline 24\n\nline 26\n\n\n\nline 30\n");
}

#[test]
fn number_nonblank_line_range_uses_file_line_numbers() {
    // Line ranges refer to lines in the file, not to the displayed non-blank numbers
    bat()
        .arg("empty_lines.txt")
        .arg("-b")
        .arg("--decorations=always")
        .arg("--line-range=19:24")
        .assert()
        .success()
        .stdout("     \n   3 line 20\n   4 line 21\n     \n     \n   5 line 24\n");
}

#[test]
fn number_nonblank_skips_blank_utf16_lines() {
    // Blank lines must be detected after decoding, otherwise the NUL bytes of a
    // UTF-16 line terminator make blank lines look non-blank
    let tmp_dir = tempdir().expect("can create temporary directory");
    for (name, bom, encode) in [
        (
            "le.txt",
            [0xFF, 0xFE],
            u16::to_le_bytes as fn(u16) -> [u8; 2],
        ),
        (
            "be.txt",
            [0xFE, 0xFF],
            u16::to_be_bytes as fn(u16) -> [u8; 2],
        ),
    ] {
        let path = tmp_dir.path().join(name);
        let mut content = bom.to_vec();
        for unit in "alpha\n\nbeta\r\n\r\ngamma\n".encode_utf16() {
            content.extend(encode(unit));
        }
        std::fs::write(&path, content).expect("can write test file");

        bat()
            .arg(&path)
            .arg("-b")
            .arg("--decorations=always")
            .assert()
            .success()
            .stdout("   1 alpha\n     \n   2 beta\r\n     \r\n   3 gamma\n");

        // The same holds with `--show-all`: three non-blank lines, so no fourth number
        bat()
            .arg(&path)
            .arg("-b")
            .arg("-A")
            .arg("--decorations=always")
            .assert()
            .success()
            .stdout(predicate::str::contains("\n   3 "))
            .stdout(predicate::str::contains("\n   4 ").not());
    }
}

#[test]
fn number_nonblank_show_all_skips_blank_lines() {
    // With `--show-all` the line terminator is rendered as a visible character,
    // which must not make a blank line count as non-blank
    for (input, expected) in [
        ("alpha\n\nbeta\n", "   1 alpha␊\n     ␊\n   2 beta␊\n"),
        (
            "alpha\r\n\r\nbeta\r\n",
            "   1 alpha␍␊\n     ␍␊\n   2 beta␍␊\n",
        ),
    ] {
        bat()
            .arg("-b")
            .arg("-A")
            .arg("--decorations=always")
            .write_stdin(input)
            .assert()
            .success()
            .stdout(expected);
    }
}

#[test]
fn number_nonblank_highlight_line_uses_file_line_numbers() {
    // `--highlight-line 5` must highlight line 5 of the file ("line 5")
    bat()
        .arg("empty_lines.txt")
        .arg("-b")
        .arg("--decorations=always")
        .arg("--color=always")
        .arg("--theme=ansi")
        .arg("--line-range=1:5")
        .arg("--highlight-line=5")
        .assert()
        .success()
        .stdout(predicate::str::contains("\x1B[4mline 5"));
}

#[test]
fn piped_output_with_number_nonblank_flag() {
    bat()
        .arg("-b")
        .write_stdin("hello\n\nworld\n")
        .assert()
        .success()
        .stdout("   1 hello\n     \n   2 world\n");
}

#[test]
fn line_range_2_3() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=2:3")
        .assert()
        .success()
        .stdout("line 2\nline 3\n");
}

#[test]
fn line_range_up_to_2_from_back() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=:-2")
        .assert()
        .success()
        .stdout("line 1\nline 2\nline 3\nline 4\nline 5\nline 6\nline 7\nline 8\n");
}

#[test]
fn line_range_up_to_2_from_back_single_line_is_empty() {
    bat()
        .arg("single-line.txt")
        .arg("--line-range=:-2")
        .assert()
        .success()
        .stdout("");
}

#[test]
fn highlight_line_offset_from_end() {
    // `--highlight-line` accepts the same offsets from the end as `--line-range`
    // and must highlight the same lines as the equivalent absolute range.
    let highlight = |range: &str| {
        let output = bat()
            .arg("--color=always")
            .arg("--style=numbers")
            .arg(format!("--highlight-line={range}"))
            .write_stdin("line 1\nline 2\nline 3\nline 4\nline 5\n")
            .assert()
            .success()
            .get_output()
            .stdout
            .clone();
        String::from_utf8(output).expect("valid UTF-8")
    };

    let plain = highlight("0");
    assert_ne!(highlight("4:5"), plain);
    assert_ne!(highlight("1:4"), plain);
    assert_eq!(highlight("-2:"), highlight("4:5"));
    assert_eq!(highlight(":-1"), highlight("1:4"));
}

#[test]
fn line_range_from_back_last_two() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=-2:")
        .assert()
        .success()
        .stdout("line 9\nline 10\n");
}

#[test]
fn line_range_from_back_last_two_single_line_eq_sep() {
    bat()
        .arg("single-line.txt")
        .arg("--line-range=-2:")
        .assert()
        .success()
        .stdout("Single Line");
}

#[test]
fn line_range_from_back_last_two_single_line_no_sep() {
    bat()
        .arg("single-line.txt")
        .arg("--line-range")
        .arg("-2:")
        .assert()
        .success()
        .stdout("Single Line");
}

#[test]
fn line_range_first_two() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=:2")
        .assert()
        .success()
        .stdout("line 1\nline 2\n");
}

#[test]
fn line_range_last_3() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=8:")
        .assert()
        .success()
        .stdout("line 8\nline 9\nline 10\n");
}

#[test]
fn line_range_multiple() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=1:2")
        .arg("--line-range=4:4")
        .assert()
        .success()
        .stdout("line 1\nline 2\nline 4\n");
}

#[test]
fn snip_at_terminal_width_one_does_not_panic() {
    bat()
        .arg("multiline.txt")
        .arg("--style=snip")
        .arg("--color=always")
        .arg("--terminal-width=1")
        .arg("--line-range=1:2")
        .arg("--line-range=4:4")
        .assert()
        .success();
}

#[test]
fn wide_char_at_terminal_width_one_with_background_does_not_panic() {
    // A double-width character does not fit in a one-column line. The cursor then moves past
    // `cursor_max`, so the background fill must not subtract without checking (see #3844).
    bat()
        .arg("--color=always")
        .arg("--paging=never")
        .arg("--wrap=character")
        .arg("--terminal-width=1")
        .arg("--highlight-line=1")
        .write_stdin("📦📦\n")
        .assert()
        .success();
}

#[test]
fn wide_char_at_terminal_width_one_does_not_emit_a_leading_blank_line() {
    for wrap in ["character", "word"] {
        for (input, expected) in [
            ("界\n", "界\n"),
            ("界界\n", "界\n界\n"),
            ("a界b\n", "a\n界\nb\n"),
            ("👩\u{200d}💻x\n", "👩\u{200d}💻\nx\n"),
        ] {
            bat()
                .args([
                    "--wrap",
                    wrap,
                    "--terminal-width=1",
                    "--style=plain",
                    "--decorations=always",
                    "--color=never",
                ])
                .write_stdin(input)
                .assert()
                .success()
                .stdout(expected)
                .stderr("");
        }
    }
}

#[test]
fn word_wrap_at_terminal_width_one_does_not_emit_a_blank_line_after_a_wrap() {
    bat()
        .args([
            "--wrap=word",
            "--terminal-width=1",
            "--style=plain",
            "--decorations=always",
            "--color=never",
        ])
        .write_stdin("a 界\n")
        .assert()
        .success()
        .stdout("a\n界\n")
        .stderr("");
}

#[test]
fn wide_char_wrap_layout_at_normal_width_and_with_line_numbers_is_unchanged() {
    for wrap in ["character", "word"] {
        bat()
            .args([
                "--wrap",
                wrap,
                "--terminal-width=2",
                "--style=plain",
                "--decorations=always",
                "--color=never",
            ])
            .write_stdin("界\n")
            .assert()
            .success()
            .stdout("界\n")
            .stderr("");

        bat()
            .args([
                "--wrap",
                wrap,
                "--terminal-width=1",
                "--style=plain",
                "--decorations=always",
                "--color=never",
            ])
            .write_stdin("ab\n")
            .assert()
            .success()
            .stdout("a\nb\n")
            .stderr("");
    }

    bat()
        .args([
            "--wrap=character",
            "--terminal-width=10",
            "--style=numbers",
            "--decorations=always",
            "--color=never",
        ])
        .write_stdin("界界界\nabc\n")
        .assert()
        .success()
        .stdout("   1 界界\n     界\n   2 abc\n")
        .stderr("");
}

#[test]
fn line_range_multiple_with_context() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=2::1")
        .arg("--line-range=8::1")
        .assert()
        .success()
        .stdout("line 1\nline 2\nline 3\nline 7\nline 8\nline 9\n");
}

#[test]
fn line_range_context_around_single_line() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=5::2")
        .assert()
        .success()
        .stdout("line 3\nline 4\nline 5\nline 6\nline 7\n");
}

#[test]
fn line_range_context_around_single_line_minimal() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=5::1")
        .assert()
        .success()
        .stdout("line 4\nline 5\nline 6\n");
}

#[test]
fn line_range_context_around_range() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=4:6:2")
        .assert()
        .success()
        .stdout("line 2\nline 3\nline 4\nline 5\nline 6\nline 7\nline 8\n");
}

#[test]
fn line_range_context_at_file_boundaries() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=1::2")
        .assert()
        .success()
        .stdout("line 1\nline 2\nline 3\n");
}

#[test]
fn line_range_context_at_end_of_file() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=10::2")
        .assert()
        .success()
        .stdout("line 8\nline 9\nline 10\n");
}

#[test]
fn line_range_context_zero() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=5::0")
        .assert()
        .success()
        .stdout("line 5\n");
}

#[test]
fn line_range_context_negative_single_line() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=5::-1")
        .assert()
        .failure()
        .stderr(predicate::str::contains(
            "Invalid context number in N::C format",
        ));
}

#[test]
fn line_range_context_negative_range() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=5:6:-1")
        .assert()
        .failure()
        .stderr(predicate::str::contains(
            "Invalid context number in N:M:C format",
        ));
}

#[test]
fn line_range_context_non_numeric_single_line() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=10::abc")
        .assert()
        .failure()
        .stderr(predicate::str::contains(
            "Invalid context number in N::C format",
        ));
}

#[test]
fn line_range_context_non_numeric_range() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=10:12:xyz")
        .assert()
        .failure()
        .stderr(predicate::str::contains(
            "Invalid context number in N:M:C format",
        ));
}

#[test]
fn line_range_context_very_large() {
    bat()
        .arg("multiline.txt")
        .arg("--line-range=10::999999")
        .assert()
        .success()
        .stdout(
            "line 1\nline 2\nline 3\nline 4\nline 5\nline 6\nline 7\nline 8\nline 9\nline 10\n",
        );
}

#[test]
fn piped_output_with_implicit_auto_style() {
    bat()
        .write_stdin("hello\nworld\n")
        .assert()
        .success()
        .stdout("hello\nworld\n");
}

#[test]
fn piped_output_with_line_number_flag() {
    bat()
        .arg("--number")
        .write_stdin("hello\nworld\n")
        .assert()
        .success()
        .stdout("   1 hello\n   2 world\n");
}

#[test]
fn piped_output_with_line_numbers_style_flag() {
    bat()
        .arg("--style=numbers")
        .write_stdin("hello\nworld\n")
        .assert()
        .success()
        .stdout("hello\nworld\n");
}

#[test]
fn piped_output_with_line_numbers_with_header_grid_style_flag() {
    // style ignored because non-interactive
    bat()
        .arg("--style=header,grid,numbers")
        .write_stdin("hello\nworld\n")
        .assert()
        .success()
        .stdout("hello\nworld\n");
}

#[test]
fn piped_output_with_color_always_and_auto_decorations_is_plain() {
    // `--decorations=auto` must not enable decorations when stdout is not a terminal,
    // even if `--color=always` forces colorized output.
    bat()
        .arg("multiline.txt")
        .arg("--color=always")
        .arg("--decorations=auto")
        .assert()
        .success()
        .stdout(predicate::str::contains("\u{1b}["))
        .stdout(predicate::str::contains("File:").not())
        .stdout(predicate::str::contains("\u{2502}").not());
}

#[test]
fn piped_output_with_color_always_ignores_style_decorations_when_auto() {
    bat()
        .arg("multiline.txt")
        .arg("--color=always")
        .arg("--decorations=auto")
        .arg("--style=full")
        .assert()
        .success()
        .stdout(predicate::str::contains("File:").not())
        .stdout(predicate::str::contains("\u{2502}").not());
}

#[test]
fn piped_output_with_color_always_and_always_decorations_keeps_decorations() {
    bat()
        .arg("multiline.txt")
        .arg("--color=always")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout(predicate::str::contains("File:"));
}

#[test]
fn piped_output_with_auto_style() {
    bat()
        .arg("--style=auto")
        .write_stdin("hello\nworld\n")
        .assert()
        .success()
        .stdout("hello\nworld\n"); // Should be plain when piped
}

#[test]
fn piped_output_with_default_style_flag() {
    bat()
        // console falls back to 79 columns on Windows and 80 elsewhere
        .arg("--terminal-width=80")
        .arg("--style=default")
        .arg("--decorations=always")
        .write_stdin("hello\nworld\n")
        .assert()
        .success()
        .stdout(
            "─────┬──────────────────────────────────────────────────────────────────────────
     │ STDIN
─────┼──────────────────────────────────────────────────────────────────────────
   1 │ hello
   2 │ world
─────┴──────────────────────────────────────────────────────────────────────────
",
        );
}

#[test]
fn repeated_boolean_flag_is_accepted() {
    // A flag in the config file is prepended to the command line, so a user
    // who has `--show-all` in their config and also types `-A` ends up passing
    // it twice. That must not be an error.
    bat()
        .arg("empty_lines.txt")
        .arg("--show-all")
        .arg("--show-all")
        .assert()
        .success();
}

#[test]
fn boolean_flag_in_config_and_on_command_line() {
    bat_with_config()
        .env("BAT_CONFIG_PATH", "bat-show-all.conf")
        .arg("empty_lines.txt")
        .arg("--show-all")
        .arg("--paging=never")
        .assert()
        .success();
}

#[test]
fn repeated_valued_option_is_accepted() {
    // Options that take a value must be repeatable (last value wins) just like
    // boolean flags, otherwise a value from the config file cannot be
    // overridden on the command line.
    for options in [
        ["--binary=as-text", "--binary=no-printing"],
        ["--italic-text=always", "--italic-text=never"],
        [
            "--nonprintable-notation=unicode",
            "--nonprintable-notation=caret",
        ],
        ["--fallback-syntax=bash", "--fallback-syntax=json"],
        ["--squeeze-limit=5", "--squeeze-limit=2"],
    ] {
        bat()
            .arg("test.txt")
            .args(options)
            .assert()
            .success()
            .stdout("hello world\n");
    }
}

#[test]
fn valued_option_in_config_can_be_overridden_on_command_line() {
    // The config file is prepended to the command line, so a value given in
    // both places used to be rejected as "cannot be used multiple times".
    let tmp_dir = tempdir().expect("can create temporary directory");
    let tmp_config_path = tmp_dir.path().join("config");
    std::fs::write(&tmp_config_path, "--binary=as-text").expect("can write config file");

    bat_with_config()
        .env("BAT_CONFIG_PATH", tmp_config_path.to_str().unwrap())
        .arg("test.binary")
        .arg("--binary=no-printing")
        .arg("--color=always")
        .arg("--decorations=never")
        .arg("--paging=never")
        .assert()
        .success()
        .stdout(predicate::str::contains("Binary content from"))
        .stdout(predicate::str::contains("\0").not());
}

#[test]
fn binary_warning_prefix_follows_color_option() {
    for (color, prefix) in [
        ("--color=never", "[bat warning]: Binary content from"),
        (
            "--color=always",
            "\x1B[33m[bat warning]\x1B[0m: Binary content from",
        ),
    ] {
        bat()
            .arg("test.binary")
            .arg(color)
            .arg("--decorations=always")
            .arg("--style=plain")
            .arg("--paging=never")
            .assert()
            .success()
            .stdout(predicate::str::starts_with(prefix));
    }
}

#[test]
fn squeeze_blank() {
    bat()
        .arg("empty_lines.txt")
        .arg("--squeeze-blank")
        .assert()
        .success()
        .stdout("line 1\n\nline 5\n\nline 20\nline 21\n\nline 24\n\nline 26\n\nline 30\n");
}

#[test]
fn squeeze_blank_line_numbers() {
    bat()
        .arg("empty_lines.txt")
        .arg("--squeeze-blank")
        .arg("--decorations=always")
        .arg("--number")
        .assert()
        .success()
        .stdout("   1 line 1\n   2 \n   5 line 5\n   6 \n  20 line 20\n  21 line 21\n  22 \n  24 line 24\n  25 \n  26 line 26\n  27 \n  30 line 30\n");
}

#[test]
fn squeeze_limit() {
    bat()
        .arg("empty_lines.txt")
        .arg("--squeeze-blank")
        .arg("--squeeze-limit=2")
        .assert()
        .success()
        .stdout("line 1\n\n\nline 5\n\n\nline 20\nline 21\n\n\nline 24\n\nline 26\n\n\nline 30\n");

    bat()
        .arg("empty_lines.txt")
        .arg("--squeeze-blank")
        .arg("--squeeze-limit=5")
        .assert()
        .success()
        .stdout("line 1\n\n\n\nline 5\n\n\n\n\n\nline 20\nline 21\n\n\nline 24\n\nline 26\n\n\n\nline 30\n");
}

#[test]
fn squeeze_limit_line_numbers() {
    bat()
        .arg("empty_lines.txt")
        .arg("--squeeze-blank")
        .arg("--squeeze-limit=2")
        .arg("--decorations=always")
        .arg("--number")
        .assert()
        .success()
        .stdout("   1 line 1\n   2 \n   3 \n   5 line 5\n   6 \n   7 \n  20 line 20\n  21 line 21\n  22 \n  23 \n  24 line 24\n  25 \n  26 line 26\n  27 \n  28 \n  30 line 30\n");

    bat()
        .arg("empty_lines.txt")
        .arg("--squeeze-blank")
        .arg("--squeeze-limit=5")
        .arg("--decorations=always")
        .arg("--number")
        .assert()
        .success()
        .stdout("   1 line 1\n   2 \n   3 \n   4 \n   5 line 5\n   6 \n   7 \n   8 \n   9 \n  10 \n  20 line 20\n  21 line 21\n  22 \n  23 \n  24 line 24\n  25 \n  26 line 26\n  27 \n  28 \n  29 \n  30 line 30\n");
}

#[test]
fn squeeze_blank_show_all() {
    for (notation, line_ending, marker) in [
        ("unicode", "\n", "␊"),
        ("caret", "\n", "^J"),
        ("unicode", "\r\n", "␍␊"),
        ("caret", "\r\n", "^M^J"),
    ] {
        bat()
            .args([
                "--show-all",
                "--squeeze-blank",
                "--decorations=always",
                "--style=plain",
                "--color=never",
                "--paging=never",
                "--wrap=never",
            ])
            .arg(format!("--nonprintable-notation={notation}"))
            .write_stdin(format!(
                "a{line_ending}{line_ending}{line_ending}{line_ending}b{line_ending}"
            ))
            .assert()
            .success()
            .stdout(format!("a{marker}\n{marker}\nb{marker}\n"))
            .stderr("");
    }
}

#[test]
fn squeeze_limit_show_all() {
    for (limit, expected) in [("0", "a␊\nb␊\n"), ("2", "a␊\n␊\n␊\nb␊\n")] {
        bat()
            .args([
                "--show-all",
                "--squeeze-blank",
                "--decorations=always",
                "--style=plain",
                "--color=never",
                "--paging=never",
                "--wrap=never",
            ])
            .arg(format!("--squeeze-limit={limit}"))
            .write_stdin("a\n\n\n\nb\n")
            .assert()
            .success()
            .stdout(expected)
            .stderr("");
    }
}

#[test]
fn squeeze_blank_show_all_line_numbers() {
    bat()
        .args([
            "--show-all",
            "--squeeze-blank",
            "--decorations=always",
            "--style=numbers",
            "--color=never",
            "--paging=never",
            "--wrap=never",
            "--terminal-width=40",
        ])
        .write_stdin("a\n\n\n\nb\n")
        .assert()
        .success()
        .stdout("   1 a␊\n   2 ␊\n   5 b␊\n")
        .stderr("");
}

#[test]
fn squeeze_blank_show_all_preserves_literal_markers() {
    for (notation, literal, rendered, marker) in [
        ("unicode", "␊", "\\u{240a}", "␊"),
        ("caret", "^J", "^J", "^J"),
    ] {
        bat()
            .args([
                "--show-all",
                "--squeeze-blank",
                "--squeeze-limit=0",
                "--decorations=always",
                "--style=plain",
                "--color=never",
                "--paging=never",
                "--wrap=never",
            ])
            .arg(format!("--nonprintable-notation={notation}"))
            .write_stdin(format!("\n\n{literal}\n\n\n{literal}"))
            .assert()
            .success()
            .stdout(format!("{rendered}{marker}\n{rendered}"))
            .stderr("");
    }
}

#[test]
fn squeeze_blank_show_all_preserves_embedded_utf16_bom() {
    for (encode, marker) in [
        (u16::to_le_bytes as fn(u16) -> [u8; 2], r"\xFF\xFE"),
        (u16::to_be_bytes as fn(u16) -> [u8; 2], r"\xFE\xFF"),
    ] {
        let input = "\u{feff}a\n\n\u{feff}\nb\n"
            .encode_utf16()
            .flat_map(encode)
            .collect::<Vec<_>>();
        let output = bat()
            .args([
                "--show-all",
                "--squeeze-blank",
                "--decorations=always",
                "--style=plain",
                "--color=never",
                "--paging=never",
                "--wrap=never",
            ])
            .write_stdin(input)
            .assert()
            .success();
        let text = std::str::from_utf8(&output.get_output().stdout).unwrap();
        assert_eq!(text.matches(marker).count(), 2, "{text:?}");
    }
}

#[test]
fn squeeze_blank_show_all_space_resets_empty_run() {
    bat()
        .args([
            "--show-all",
            "--squeeze-blank",
            "--decorations=always",
            "--style=plain",
            "--color=never",
            "--paging=never",
            "--wrap=never",
        ])
        .write_stdin("\n\n \n\n\n")
        .assert()
        .success()
        .stdout("␊\n·␊\n␊\n")
        .stderr("");
}

#[test]
fn squeeze_blank_show_all_unbuffered_partial_lines() {
    use std::io::Read;

    let input = b"seed\n"
        .as_slice()
        .chain(b"a".as_slice())
        .chain(b"\n".as_slice())
        .chain(b"b\n".as_slice());
    let config = bat::config::Config {
        unbuffered: true,
        show_nonprintable: true,
        nonprintable_notation: bat::NonprintableNotation::Unicode,
        squeeze_lines: Some(0),
        term_width: 40,
        theme: "Monokai Extended".to_owned(),
        ..Default::default()
    };
    let assets = bat::assets::HighlightingAssets::from_binary();
    let mut output = String::new();

    assert!(bat::controller::Controller::new(&config, &assets)
        .run(
            vec![bat::input::Input::from_reader(Box::new(input))],
            Some(&mut bat::output::OutputHandle::FmtWrite(&mut output)),
        )
        .unwrap());
    assert_eq!(output, "seed␊\na␊\nb␊\n");
}

#[test]
fn list_themes_with_colors() {
    let default_theme_chunk = "Monokai Extended\x1B[0m (default)";
    let default_light_theme_chunk = "Monokai Extended Light\x1B[0m (default light)";

    bat()
        .arg("--color=always")
        .arg("--list-themes")
        .assert()
        .success()
        .stdout(predicate::str::contains("DarkNeon").normalize())
        .stdout(predicate::str::contains(default_theme_chunk).normalize())
        .stdout(predicate::str::contains(default_light_theme_chunk).normalize())
        .stdout(predicate::str::contains("Output the square of a number.").normalize());
}

#[test]
fn list_themes_without_colors() {
    let default_theme_chunk = "Monokai Extended (default)";
    let default_light_theme_chunk = "Monokai Extended Light (default light)";

    bat()
        .arg("--color=never")
        .arg("--decorations=always") // trick bat into setting `Config::loop_through` to false
        .arg("--list-themes")
        .assert()
        .success()
        .stdout(predicate::str::contains("DarkNeon").normalize())
        .stdout(predicate::str::contains(default_theme_chunk).normalize())
        .stdout(predicate::str::contains(default_light_theme_chunk).normalize());
}

#[test]
fn list_themes_to_piped_output() {
    bat().arg("--list-themes").assert().success().stdout(
        predicate::str::contains("(default)")
            .not()
            .and(predicate::str::contains("(default light)").not())
            .and(predicate::str::contains("(default dark)").not()),
    );
}

#[test]
#[serial]
fn list_languages() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .env("PAGER", mocked_pagers::from("echo pager-output"))
            .arg("--list-languages")
            .arg("--paging=never")
            .assert()
            .success()
            .stdout(predicate::str::contains("Rust").normalize())
            .stdout(predicate::str::contains("pager-output").not());
    });
}

#[test]
#[serial]
fn list_languages_respects_paging_always() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .env("BAT_PAGER", mocked_pagers::from("echo pager-output"))
            .arg("--list-languages")
            .arg("--paging=always")
            .assert()
            .success()
            .stdout(predicate::str::contains("pager-output\n").normalize());
    });
}

#[test]
fn list_languages_ignores_input_processing_options() {
    let baseline = bat()
        .args(["--list-languages", "--paging=never", "--color=always"])
        .assert()
        .success()
        .stderr("")
        .get_output()
        .stdout
        .clone();
    assert!(from_utf8(&baseline).unwrap().contains("\x1B[32mrs\x1B[0m"));

    for extra_arg in [
        "--sanitize=always",
        "--strip-ansi=always",
        "--fallback-syntax=Rust",
        "--language=Rust",
        "--show-all",
        "--line-range=1:1",
    ] {
        bat()
            .args([
                "--list-languages",
                "--paging=never",
                "--color=always",
                extra_arg,
            ])
            .assert()
            .success()
            .stderr("")
            .stdout(baseline.clone());
    }

    let piped_baseline = bat()
        .args(["--list-languages", "--paging=never"])
        .assert()
        .success()
        .stderr("")
        .get_output()
        .stdout
        .clone();
    assert!(from_utf8(&piped_baseline).unwrap().contains("Rust:"));

    for extra_arg in ["--show-all", "--line-range=1:1"] {
        bat()
            .args(["--list-languages", "--paging=never", extra_arg])
            .assert()
            .success()
            .stderr("")
            .stdout(piped_baseline.clone());
    }
}

#[test]
#[cfg(feature = "git")]
fn list_languages_works_with_diff_option() {
    bat()
        .args(["--list-languages", "--paging=never", "--diff"])
        .assert()
        .success()
        .stderr("")
        .stdout(predicate::str::contains("Rust:"));

    bat()
        .args([
            "--list-languages",
            "--paging=never",
            "--color=always",
            "--diff",
        ])
        .assert()
        .success()
        .stderr("")
        .stdout(
            predicate::str::contains("Rust").and(predicate::str::contains("\x1B[32mrs\x1B[0m")),
        );
}

#[test]
fn list_languages_does_not_panic_on_closed_stdout() {
    assert_quiet_exit_when_stdout_is_closed(
        &mut bat_raw_command(),
        &["--list-languages", "--paging=never"],
    );
}

#[test]
#[cfg_attr(
    any(not(feature = "git"), feature = "lessopen", target_os = "windows"),
    ignore
)]
fn short_help() {
    test_help("-h", "../doc/short-help.txt");
}

#[test]
#[cfg_attr(
    any(not(feature = "git"), feature = "lessopen", target_os = "windows"),
    ignore
)]
fn long_help() {
    test_help("--help", "../doc/long-help.txt");
}

fn test_help(arg: &str, expect_file: &str) {
    let assert = bat().arg(arg).assert();
    expect_test::expect_file![expect_file]
        .assert_eq(&String::from_utf8_lossy(&assert.get_output().stdout));
}

#[test]
fn short_help_with_highlighting() {
    bat()
        .arg("-h")
        .arg("--paging=never")
        .arg("--color=always")
        .assert()
        .success()
        .stdout(predicate::str::contains("\x1B["))
        .stdout(predicate::str::contains("Usage:"))
        .stdout(predicate::str::contains("Options:"));
}

#[test]
fn long_help_with_highlighting() {
    bat()
        .arg("--help")
        .arg("--paging=never")
        .arg("--color=always")
        .assert()
        .success()
        .stdout(predicate::str::contains("\x1B["))
        .stdout(predicate::str::contains("Usage:"))
        .stdout(predicate::str::contains("Options:"));
}

#[test]
fn help_uses_24bit_colors_only_on_truecolor_terminals() {
    // A theme with RGB colors, which are approximated in the 256-color palette.
    const THEME: &str = "--theme=Monokai Extended";
    for help in ["-h", "--help"] {
        bat()
            .args([help, "--paging=never", "--color=always", THEME])
            .assert()
            .success()
            .stdout(predicate::str::contains("\x1B[38;5;"))
            .stdout(predicate::str::contains("\x1B[38;2;").not());

        bat()
            .env("COLORTERM", "truecolor")
            .args([help, "--paging=never", "--color=always", THEME])
            .assert()
            .success()
            .stdout(predicate::str::contains("\x1B[38;2;"))
            .stdout(predicate::str::contains("\x1B[38;5;").not());
    }
}

#[test]
fn help_with_color_never() {
    bat()
        .arg("--help")
        .arg("--color=never")
        .arg("--paging=never")
        .assert()
        .success()
        .stdout(predicate::str::contains("\x1B[").not())
        .stdout(predicate::str::contains("Usage:"));
}

#[test]
fn help_with_force_colorization_when_piped() {
    for help in ["-h", "--help"] {
        bat()
            .args([help, "--paging=never", "--force-colorization"])
            .assert()
            .success()
            .stdout(predicate::str::contains("\x1B["))
            .stdout(predicate::str::contains("Usage:"));
    }
}

#[test]
#[serial]
fn help_does_not_use_pager_when_piped() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        for help in ["-h", "--help"] {
            bat()
                .env("BAT_PAGER", mocked_pagers::from("echo pager-output"))
                .arg(help)
                .assert()
                .success()
                .stdout(predicate::str::contains("Usage:"))
                .stdout(predicate::str::contains("pager-output").not())
                .stderr("");

            bat()
                .env("BAT_PAGER", mocked_pagers::from("echo pager-output"))
                .args(["--paging=always", help])
                .assert()
                .success()
                .stdout(predicate::str::contains("pager-output"));

            bat()
                .env("BAT_PAGER", mocked_pagers::from("echo pager-output"))
                .args(["--paging=always", "-pp", help])
                .assert()
                .success()
                .stdout(predicate::str::contains("Usage:"))
                .stdout(predicate::str::contains("pager-output").not())
                .stderr("");
        }
    });
}

#[cfg(unix)]
#[test]
#[serial]
fn help_uses_pager_on_terminal() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        for help in ["-h", "--help"] {
            for (args, paged) in [
                (vec![], true),
                (vec!["--no-paging"], false),
                (vec!["-pp"], false),
            ] {
                let OpenptyResult { master, slave } = openpty(None, None).unwrap();
                let mut master = File::from(master);
                let slave = File::from(slave);
                let mut child = bat_raw_command()
                    // A fixed theme, because detecting the color scheme queries the terminal.
                    .args(["--theme=ansi", help])
                    .args(&args)
                    .env("TERM", "xterm-256color")
                    .env("BAT_PAGER", mocked_pagers::from("echo pager-output"))
                    .stdin(Stdio::null())
                    .stdout(slave.try_clone().unwrap())
                    .stderr(Stdio::piped())
                    .spawn()
                    .unwrap();

                let start = Instant::now();
                let mut stdout = Vec::new();
                loop {
                    let exited = child.try_wait().unwrap().is_some();
                    stdout.extend(read_pty_output(&mut master));
                    if exited {
                        break;
                    }
                    if start.elapsed() > CHILD_WAIT_TIMEOUT {
                        child.kill().unwrap();
                        child.wait().unwrap();
                        panic!("bat did not exit");
                    }
                }
                let output = child.wait_with_output().unwrap();
                assert!(output.status.success());
                assert!(output.stderr.is_empty());

                let stdout = String::from_utf8(stdout).unwrap();
                if paged {
                    assert!(
                        stdout.contains("pager-output"),
                        "{help} {args:?}: {stdout:?}"
                    );
                } else {
                    assert!(stdout.contains("Usage"), "{help} {args:?}: {stdout:?}");
                    assert!(
                        !stdout.contains("pager-output"),
                        "{help} {args:?}: {stdout:?}"
                    );
                }
            }
        }
    });
}

#[cfg(unix)]
#[test]
fn help_respects_no_color_on_terminal() {
    for help in ["-h", "--help"] {
        for (args, no_color, colored) in [
            (vec![], "", true),
            (vec![], "1", false),
            (vec!["--force-colorization"], "1", true),
        ] {
            let OpenptyResult { master, slave } = openpty(None, None).unwrap();
            let mut master = File::from(master);
            // Keep a slave open until the output is read: macOS discards unread PTY
            // output when the last slave closes.
            let slave = File::from(slave);
            let mut child = bat_raw_command()
                // A fixed theme, because detecting the color scheme queries the terminal.
                .args(["--paging=never", "--theme=ansi", help])
                .args(&args)
                .env("TERM", "xterm-256color")
                .env("NO_COLOR", no_color)
                .stdin(Stdio::null())
                .stdout(slave.try_clone().unwrap())
                .stderr(Stdio::piped())
                .spawn()
                .unwrap();

            // The help text does not fit in the PTY buffer, so it has to be read while the
            // child is still writing it.
            let start = Instant::now();
            let mut stdout = Vec::new();
            loop {
                let exited = child.try_wait().unwrap().is_some();
                stdout.extend(read_pty_output(&mut master));
                if exited {
                    break;
                }
                if start.elapsed() > CHILD_WAIT_TIMEOUT {
                    child.kill().unwrap();
                    child.wait().unwrap();
                    panic!("bat did not exit");
                }
            }
            let output = child.wait_with_output().unwrap();
            assert!(output.status.success());
            assert!(output.stderr.is_empty());

            let stdout = String::from_utf8(stdout).unwrap();
            assert!(stdout.contains("Usage"), "{help}: {stdout:?}");
            assert_eq!(
                stdout.contains('\x1b'),
                colored,
                "{help} {args:?} NO_COLOR={no_color:?}: {stdout:?}"
            );
        }
    }
}

fn setup_temp_file(content: &[u8]) -> io::Result<(PathBuf, tempfile::TempDir)> {
    let dir = tempfile::tempdir().expect("Couldn't create tempdir");
    let path = dir.path().join("temp_file");
    File::create(&path)?.write_all(content)?;
    Ok((path, dir))
}

#[test]
fn basic_io_cycle() -> io::Result<()> {
    let (filename, dir) = setup_temp_file(b"I am not empty")?;

    let file_out = Stdio::from(File::create(&filename)?);
    let res = bat_raw_command()
        .arg("test.txt")
        .arg(&filename)
        .stdout(file_out)
        .assert();
    drop(dir);
    res.failure();
    Ok(())
}

#[test]
fn first_file_cyclic_is_ok() -> io::Result<()> {
    let (filename, dir) = setup_temp_file(b"I am not empty")?;

    let file_out = Stdio::from(File::create(&filename)?);
    let res = bat_raw_command()
        .arg(&filename)
        .arg("test.txt")
        .stdout(file_out)
        .assert();
    drop(dir);
    res.success();
    Ok(())
}

#[test]
fn empty_file_cycle_is_ok() -> io::Result<()> {
    let (filename, dir) = setup_temp_file(b"I am not empty")?;

    let file_out = Stdio::from(File::create(&filename)?);
    let res = bat_raw_command()
        .arg("empty.txt")
        .arg(&filename)
        .stdout(file_out)
        .assert();
    drop(dir);
    res.success();
    Ok(())
}

#[test]
fn stdin_to_stdout_cycle() -> io::Result<()> {
    let (filename, dir) = setup_temp_file(b"I am not empty")?;
    let file_in = Stdio::from(File::open(&filename)?);
    let file_out = Stdio::from(File::create(&filename)?);
    let res = bat_raw_command()
        .arg("test.txt")
        .arg("-")
        .stdin(file_in)
        .stdout(file_out)
        .assert();
    drop(dir);
    res.failure();
    Ok(())
}

#[test]
fn append_to_input_is_io_cycle() -> io::Result<()> {
    for from_stdin in [false, true] {
        let (filename, _dir) = setup_temp_file(b"I am not empty")?;

        let mut command = bat_raw_command();
        if from_stdin {
            command.stdin(File::open(&filename)?);
        } else {
            command.arg(&filename);
        }
        command
            .stdout(File::options().append(true).open(&filename)?)
            .assert()
            .failure()
            .stderr(predicate::str::contains("IO circle detected"));

        assert_eq!(std::fs::read(&filename)?, b"I am not empty");
    }
    Ok(())
}

#[cfg(unix)]
#[test]
fn bat_error_to_stderr() {
    bat()
        .arg("/tmp")
        .assert()
        .failure()
        .stderr(predicate::str::contains("[bat error]"));
}

#[test]
fn directory_input_is_reported_as_directory() {
    bat()
        .arg("sub_directory")
        .assert()
        .failure()
        .stdout("")
        .stderr("[bat error]: 'sub_directory' is a directory.\n");
}

#[cfg(unix)]
#[test]
fn bat_error_respects_no_color() {
    bat()
        .env("NO_COLOR", "1")
        .arg("/tmp")
        .assert()
        .failure()
        .stderr("[bat error]: '/tmp' is a directory.\n");
}

#[test]
fn bat_warning_respects_no_color() {
    bat()
        .env("NO_COLOR", "1")
        .arg("--decorations=always")
        .arg("--style=grid,rule")
        .arg("--terminal-width=80")
        .arg("single-line.txt")
        .assert()
        .success()
        .stderr(
            "[bat warning]: Style 'rule' is a subset of style 'grid', 'rule' will not be visible.\n",
        );
}

#[cfg(unix)]
#[test]
fn bat_error_not_colored_when_stderr_is_not_a_terminal() {
    bat()
        .arg("/tmp")
        .assert()
        .failure()
        .stderr("[bat error]: '/tmp' is a directory.\n");
}

#[test]
fn bat_warning_not_colored_when_stderr_is_not_a_terminal() {
    bat()
        .arg("--decorations=always")
        .arg("--style=grid,rule")
        .arg("--terminal-width=80")
        .arg("single-line.txt")
        .assert()
        .success()
        .stderr(
            "[bat warning]: Style 'rule' is a subset of style 'grid', 'rule' will not be visible.\n",
        );
}

#[cfg(unix)]
fn bat_error_on_terminal_stderr(no_color: Option<&str>) -> String {
    let OpenptyResult { master, slave } = openpty(None, None).unwrap();
    let mut master = File::from(master);
    // Keep a slave open until the output is read: macOS discards unread PTY
    // output when the last slave closes.
    let slave = File::from(slave);
    let mut cmd = bat_raw_command();
    cmd.arg("/tmp")
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(slave.try_clone().unwrap());
    if let Some(value) = no_color {
        cmd.env("NO_COLOR", value);
    }
    let mut child = cmd.spawn().unwrap();

    if child.wait_timeout(CHILD_WAIT_TIMEOUT).unwrap().is_none() {
        child.kill().unwrap();
        child.wait().unwrap();
        panic!("bat did not exit");
    }
    assert!(!child.wait().unwrap().success());

    String::from_utf8(read_pty_output(&mut master)).unwrap()
}

#[cfg(unix)]
#[test]
fn bat_error_colored_when_stderr_is_a_terminal() {
    assert!(bat_error_on_terminal_stderr(None)
        .starts_with("\x1b[31m[bat error]\x1b[0m: '/tmp' is a directory."));
}

#[cfg(unix)]
#[test]
fn bat_error_on_terminal_respects_no_color() {
    assert!(
        bat_error_on_terminal_stderr(Some("1")).starts_with("[bat error]: '/tmp' is a directory.")
    );
}

#[cfg(unix)]
#[test]
fn no_args_doesnt_break() {
    // To simulate bat getting started from the shell, a process is created with stdin and stdout
    // as the slave end of a pseudo terminal. Although both point to the same "file", bat should
    // not exit, because in this case it is safe to read and write to the same fd, which is why
    // this test exists.

    let OpenptyResult { master, slave } = openpty(None, None).expect("Couldn't open pty.");
    let mut master = File::from(master);
    let stdin_file = File::from(slave);
    let stdout_file = stdin_file.try_clone().unwrap();
    let stdin = Stdio::from(stdin_file);
    let stdout = Stdio::from(stdout_file);

    let mut child = bat_raw_command()
        .stdin(stdin)
        .stdout(stdout)
        .env("TERM", "dumb") // Suppresses color detection
        .spawn()
        .expect("Failed to start.");

    // Some time for the child process to start and to make sure, that we can poll the exit status.
    // Although this waiting period is not necessary, it is best to keep it in and be absolutely
    // sure, that the try_wait does not error later.
    thread::sleep(SAFE_CHILD_PROCESS_CREATION_TIME);

    // The child process should be running and waiting for input,
    // therefore no exit status should be available.
    let exit_status = child
        .try_wait()
        .expect("Error polling exit status, this should never happen.");
    assert!(exit_status.is_none());

    // Write Ctrl-D (end of transmission) to the pty.
    master
        .write_all(&[0x04])
        .expect("Couldn't write EOT character to master end.");

    let exit_status = child
        .wait_timeout(CHILD_WAIT_TIMEOUT)
        .expect("Error polling exit status, this should never happen.")
        .expect("Exit status not set, but the child should have exited already.");

    assert!(exit_status.success());
}

#[test]
fn tabs_numbers() {
    bat()
        .arg("tabs.txt")
        .arg("--tabs=4")
        .arg("--style=numbers")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout(
            "   1     1   2   3   4
   2 1   ?
   3 22  ?
   4 333 ?
   5 4444    ?
   6 55555   ?
   7 666666  ?
   8 7777777 ?
   9 88888888    ?
",
        );
}

#[test]
fn tabs_passthrough_wrapped() {
    bat()
        .arg("tabs.txt")
        .arg("--tabs=0")
        .arg("--style=plain")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout(
            "	1	2	3	4
1	?
22	?
333	?
4444	?
55555	?
666666	?
7777777	?
88888888	?
",
        );
}

#[test]
fn tabs_4_wrapped() {
    bat()
        .arg("tabs.txt")
        .arg("--tabs=4")
        .arg("--style=plain")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout(
            "    1   2   3   4
1   ?
22  ?
333 ?
4444    ?
55555   ?
666666  ?
7777777 ?
88888888    ?
",
        );
}

#[test]
fn tabs_8_wrapped() {
    bat()
        .arg("tabs.txt")
        .arg("--tabs=8")
        .arg("--style=plain")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout(
            "        1       2       3       4
1       ?
22      ?
333     ?
4444    ?
55555   ?
666666  ?
7777777 ?
88888888        ?
",
        );
}

#[test]
fn tabs_passthrough() {
    bat()
        .arg("tabs.txt")
        .arg("--tabs=0")
        .arg("--style=plain")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout(
            "	1	2	3	4
1	?
22	?
333	?
4444	?
55555	?
666666	?
7777777	?
88888888	?
",
        );
}

#[test]
fn tabs_4() {
    bat()
        .arg("tabs.txt")
        .arg("--tabs=4")
        .arg("--style=plain")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout(
            "    1   2   3   4
1   ?
22  ?
333 ?
4444    ?
55555   ?
666666  ?
7777777 ?
88888888    ?
",
        );
}

#[test]
fn tabs_8() {
    bat()
        .arg("tabs.txt")
        .arg("--tabs=8")
        .arg("--style=plain")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout(
            "        1       2       3       4
1       ?
22      ?
333     ?
4444    ?
55555   ?
666666  ?
7777777 ?
88888888        ?
",
        );
}

#[test]
fn tabs_4_env_overrides_config() {
    bat_with_config()
        .env("BAT_CONFIG_PATH", "bat-tabs.conf")
        .env("BAT_TABS", "4")
        .arg("tabs.txt")
        .arg("--style=plain")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout(
            "    1   2   3   4
1   ?
22  ?
333 ?
4444    ?
55555   ?
666666  ?
7777777 ?
88888888    ?
",
        );
}

#[test]
fn tabs_4_arg_overrides_env() {
    bat_with_config()
        .env("BAT_CONFIG_PATH", "bat-tabs.conf")
        .env("BAT_TABS", "6")
        .arg("tabs.txt")
        .arg("--tabs=4")
        .arg("--style=plain")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout(
            "    1   2   3   4
1   ?
22  ?
333 ?
4444    ?
55555   ?
666666  ?
7777777 ?
88888888    ?
",
        );
}

#[test]
fn tabs_4_arg_overrides_env_noconfig() {
    bat()
        .env("BAT_TABS", "6")
        .arg("tabs.txt")
        .arg("--tabs=4")
        .arg("--style=plain")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout(
            "    1   2   3   4
1   ?
22  ?
333 ?
4444    ?
55555   ?
666666  ?
7777777 ?
88888888    ?
",
        );
}

#[test]
fn terminal_width_env_var_is_respected() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    let tmp_path = tmp_dir.path().join("long.txt");
    std::fs::write(
        &tmp_path,
        "0123456789abcdef0123456789abcdef0123456789abcdef\n",
    )
    .expect("can write temporary file");

    bat()
        .env("BAT_WIDTH", "20")
        .arg(&tmp_path)
        .arg("--paging=never")
        .arg("--color=never")
        .arg("--style=numbers")
        .arg("--decorations=always")
        .arg("--wrap=character")
        .assert()
        .success()
        .stdout("   1 0123456789abcde\n     f0123456789abcd\n     ef0123456789abc\n     def\n")
        .stderr("");
}

#[test]
fn terminal_width_arg_overrides_env() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    let tmp_path = tmp_dir.path().join("long.txt");
    std::fs::write(
        &tmp_path,
        "0123456789abcdef0123456789abcdef0123456789abcdef\n",
    )
    .expect("can write temporary file");

    bat()
        .env("BAT_WIDTH", "20")
        .arg(&tmp_path)
        .arg("--paging=never")
        .arg("--color=never")
        .arg("--style=numbers")
        .arg("--decorations=always")
        .arg("--wrap=character")
        .arg("--terminal-width=10")
        .assert()
        .success()
        .stdout(
            "   1 01234\n     56789\n     abcde\n     f0123\n     45678\n     9abcd\n     ef012\n     34567\n     89abc\n     def\n",
        )
        .stderr("");
}

#[test]
fn fail_non_existing() {
    bat().arg("non-existing-file").assert().failure();
}

#[test]
fn fail_directory() {
    bat().arg("sub_directory").assert().failure();
}

#[test]
fn failed_input_does_not_add_padding_before_first_printed_file() {
    bat()
        .arg("--paging=never")
        .arg("--decorations=always")
        .arg("--style=header")
        .arg("sub_directory")
        .arg("test.txt")
        .assert()
        .stdout("File: test.txt\nhello world\n")
        .failure();
}

#[test]
fn do_not_exit_directory() {
    bat()
        .arg("sub_directory")
        .arg("test.txt")
        .assert()
        .stdout("hello world\n")
        .failure();
}

#[test]
#[serial]
fn pager_basic() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .env("PAGER", mocked_pagers::from("echo pager-output"))
            .arg("--paging=always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::str::contains("pager-output\n").normalize());
    });
}

#[test]
#[serial]
fn pager_basic_arg() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .arg(format!(
                "--pager={}",
                mocked_pagers::from("echo pager-output")
            ))
            .arg("--paging=always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::str::contains("pager-output\n").normalize());
    });
}

#[test]
#[serial]
fn pager_overwrite() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .env("PAGER", mocked_pagers::from("echo other-pager"))
            .env("BAT_PAGER", mocked_pagers::from("echo pager-output"))
            .arg("--paging=always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::str::contains("pager-output\n").normalize());
    });
}

#[cfg(windows)]
#[test]
fn pager_windows_absolute_path() {
    let pager = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests")
        .join("mocked-pagers")
        .join("echo.bat");
    bat()
        .env("BAT_PAGER", format!("\"{}\" pager-output", pager.display()))
        .arg("--paging=always")
        .arg("test.txt")
        .assert()
        .success()
        .stdout(predicate::str::contains("pager-output\n").normalize());
}

#[cfg(windows)]
#[test]
fn pager_windows_path_with_apostrophe() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    let pager_dir = tmp_dir.path().join("O'Neil");
    std::fs::create_dir(&pager_dir).expect("can create pager directory");
    let pager = pager_dir.join("echo.bat");
    std::fs::copy(
        Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("tests")
            .join("mocked-pagers")
            .join("echo.bat"),
        &pager,
    )
    .expect("can copy mocked pager");
    bat()
        .env("BAT_PAGER", format!("{} pager-output", pager.display()))
        .arg("--paging=always")
        .arg("test.txt")
        .assert()
        .success()
        .stdout(predicate::str::contains("pager-output\n").normalize());
}

#[test]
fn pager_disable() {
    bat()
        .env("PAGER", "echo other-pager")
        .env("BAT_PAGER", "")
        .arg("--paging=always")
        .arg("test.txt")
        .assert()
        .success()
        .stdout(predicate::eq("hello world\n").normalize());
}

#[test]
#[serial]
fn pager_arg_override_env_withconfig() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat_with_config()
            .env("BAT_CONFIG_PATH", get_config())
            .env("PAGER", mocked_pagers::from("echo another-pager"))
            .env("BAT_PAGER", mocked_pagers::from("echo other-pager"))
            .arg(format!(
                "--pager={}",
                mocked_pagers::from("echo pager-output")
            ))
            .arg("--paging=always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::str::contains("pager-output\n").normalize());
    });
}

#[test]
#[serial]
fn pager_arg_override_env_noconfig() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .env("PAGER", mocked_pagers::from("echo another-pager"))
            .env("BAT_PAGER", mocked_pagers::from("echo other-pager"))
            .arg(format!(
                "--pager={}",
                mocked_pagers::from("echo pager-output")
            ))
            .arg("--paging=always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::str::contains("pager-output\n").normalize());
    });
}

#[test]
#[serial]
fn pager_env_bat_pager_override_config() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat_with_config()
            .env("BAT_CONFIG_PATH", get_config())
            .env("PAGER", mocked_pagers::from("echo other-pager"))
            .env("BAT_PAGER", mocked_pagers::from("echo pager-output"))
            .arg("--paging=always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::str::contains("pager-output\n").normalize());
    });
}

#[test]
#[serial]
fn pager_env_pager_nooverride_config() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat_with_config()
            .env("BAT_CONFIG_PATH", get_config())
            .env("PAGER", mocked_pagers::from("echo other-pager"))
            .arg("--paging=always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::str::contains("dummy-pager-from-config\n").normalize());
    });
}

#[test]
fn env_var_pager_value_bat() {
    bat()
        .env("PAGER", "bat")
        .arg("--paging=always")
        .arg("test.txt")
        .assert()
        .success()
        .stdout(predicate::eq("hello world\n").normalize());
}

#[test]
fn env_var_bat_pager_value_bat() {
    bat()
        .env("BAT_PAGER", "bat")
        .arg("--paging=always")
        .arg("test.txt")
        .assert()
        .failure()
        .stderr(predicate::str::contains("bat as a pager is disallowed"));
}

#[test]
fn pager_value_bat() {
    bat()
        .arg("--pager=bat")
        .arg("--paging=always")
        .arg("test.txt")
        .assert()
        .failure()
        .stderr(predicate::str::contains("bat as a pager is disallowed"));
}

/// We shall use less instead of most if PAGER is used since PAGER
/// is a generic env var
#[test]
#[serial] // Because of PATH
fn pager_most_from_pager_env_var() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        // If the output is not "I am most" then we know 'most' is not used
        bat()
            .env("PAGER", mocked_pagers::from("most"))
            .arg("--paging=always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::eq("hello world\n").normalize());
    });
}

/// If the bat-specific BAT_PAGER is used, obey the wish of the user
/// and allow 'most'
#[test]
#[serial] // Because of PATH
fn pager_most_from_bat_pager_env_var() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .env("BAT_PAGER", mocked_pagers::from("most"))
            .arg("--paging=always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::str::contains("I am most"));
    });
}

/// Same reasoning with --pager as with BAT_PAGER
#[test]
#[serial] // Because of PATH
fn pager_most_from_pager_arg() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .arg("--paging=always")
            .arg(format!("--pager={}", mocked_pagers::from("most")))
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::str::contains("I am most"));
    });
}

/// Make sure the logic for 'most' applies even if an argument is passed
#[test]
#[serial] // Because of PATH
fn pager_most_with_arg() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .env("PAGER", format!("{} -w", mocked_pagers::from("most")))
            .arg("--paging=always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::eq("hello world\n").normalize());
    });
}

/// Sanity check that 'more' is treated like 'most'
#[test]
#[serial] // Because of PATH
fn pager_more() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .env("PAGER", mocked_pagers::from("more"))
            .arg("--paging=always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::eq("hello world\n").normalize());
    });
}

#[test]
fn alias_pager_disable() {
    bat()
        .env("PAGER", "echo other-pager")
        .arg("-P")
        .arg("test.txt")
        .assert()
        .success()
        .stdout(predicate::eq("hello world\n").normalize());
}

#[test]
#[serial]
fn alias_pager_disable_long_overrides_short() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .env("PAGER", mocked_pagers::from("echo pager-output"))
            .arg("-P")
            .arg("--paging=always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::str::contains("pager-output\n").normalize());
    });
}

#[test]
fn disable_pager_if_disable_paging_flag_comes_after_paging() {
    bat()
        .env("PAGER", "echo pager-output")
        .arg("--paging=always")
        .arg("-P")
        .arg("test.txt")
        .assert()
        .success()
        .stdout(predicate::eq("hello world\n").normalize());
}

#[test]
fn disable_pager_if_pp_flag_comes_after_paging() {
    bat()
        .env("PAGER", "echo pager-output")
        .arg("--paging=always")
        .arg("-pp")
        .arg("test.txt")
        .assert()
        .success()
        .stdout(predicate::eq("hello world\n").normalize());
}

#[test]
#[serial]
fn enable_pager_if_disable_paging_flag_comes_before_paging() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .env("PAGER", mocked_pagers::from("echo pager-output"))
            .arg("-P")
            .arg("--paging=always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::str::contains("pager-output\n").normalize());
    });
}

#[test]
#[serial]
fn enable_pager_if_pp_flag_comes_before_paging() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .env("PAGER", mocked_pagers::from("echo pager-output"))
            .arg("-pp")
            .arg("--paging=always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::str::contains("pager-output\n").normalize());
    });
}

#[test]
fn paging_does_not_override_simple_plain() {
    bat()
        .env("PAGER", "echo pager-output")
        .arg("--decorations=always")
        .arg("--plain")
        .arg("--paging=never")
        .arg("test.txt")
        .assert()
        .success()
        .stdout(predicate::eq("hello world\n"));
}

#[test]
#[serial]
fn simple_plain_does_not_override_paging() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .env("PAGER", mocked_pagers::from("echo pager-output"))
            .arg("--paging=always")
            .arg("--plain")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::str::contains("pager-output\n").normalize());
    });
}

#[test]
fn pager_failed_to_parse() {
    bat()
        .env("BAT_PAGER", "mismatched-quotes 'a")
        .arg("--paging=always")
        .arg("test.txt")
        .assert()
        .failure()
        .stderr(predicate::str::contains("Could not parse pager command"));
}

#[test]
#[serial]
fn pager_missing_warning() {
    bat()
        .env("BAT_PAGER", "nonexistent-pager-xyz-missing")
        .arg("--paging=always")
        .arg("test.txt")
        .assert()
        .success()
        .stderr(predicate::str::contains("[bat warning]"))
        .stderr(predicate::str::contains("not found"))
        .stderr(predicate::str::contains("nonexistent-pager-xyz-missing"))
        .stdout(predicate::str::contains("hello world\n"));
}

#[test]
#[serial]
fn env_var_bat_paging() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .env("BAT_PAGER", mocked_pagers::from("echo pager-output"))
            .env("BAT_PAGING", "always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::str::contains("pager-output\n").normalize());
    });
}

#[test]
fn empty_selection_env_vars_are_ignored() {
    for key in ["BAT_STYLE", "BAT_TABS", "BAT_WIDTH", "BAT_PAGING"] {
        bat()
            .env(key, "")
            .arg("test.txt")
            .assert()
            .success()
            .stdout("hello world\n")
            .stderr("");
    }
}

#[test]
fn empty_bat_style_does_not_override_command_line_style() {
    bat()
        .env("BAT_STYLE", "")
        .arg("--style=plain")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n")
        .stderr("");
}

#[test]
fn basic_set_terminal_title() {
    bat()
        .env("BAT_PAGER", "cat")
        .arg("--paging=always")
        .arg("--set-terminal-title")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("\u{1b}]0;bat: test.txt\x07hello world\n")
        .stderr("");
}

#[test]
fn diagnostic_sanity_check() {
    bat()
        .arg("--diagnostic")
        .assert()
        .success()
        .stdout(predicate::str::contains("BAT_PAGER="))
        .stdout(predicate::str::contains("BAT_WIDTH="))
        .stdout(predicate::str::contains("BAT_CONFIG_DIR="))
        .stderr("");
}

fn config_terminator_command(tmp_dir: &Path) -> assert_cmd::Command {
    let mut command = bat_with_config();
    command
        .current_dir(tmp_dir)
        .env("BAT_CONFIG_PATH", tmp_dir.join("config"))
        .env("BAT_CONFIG_DIR", tmp_dir)
        .env("BAT_CACHE_PATH", tmp_dir.join("cache-unused"))
        .env("BAT_PAGER", tmp_dir.join("pager-unused"))
        .args([
            "--paging=never",
            "--color=never",
            "--style=plain",
            "--wrap=never",
            "--theme=Monokai Extended",
        ])
        .timeout(std::time::Duration::from_secs(10));
    command
}

#[test]
fn config_terminator_filenames_preserve_config_and_bat_opts() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    std::fs::write(tmp_dir.path().join("input.txt"), "first\nsecond\n")
        .expect("can write temporary file");

    for bat_opts in [None, Some("--line-range=2:2")] {
        let config = if bat_opts.is_some() {
            "--invalid-option"
        } else {
            "--line-range=2:2"
        };
        std::fs::write(tmp_dir.path().join("config"), config).expect("can write config file");

        for filename in [
            "--no-config",
            "--version",
            "-V",
            "--diagnostic",
            "--diagnostics",
        ] {
            std::fs::write(tmp_dir.path().join(filename), "first\nsecond\n")
                .expect("can write temporary file");

            for input in [filename.to_string(), format!("./{filename}")] {
                let mut command = config_terminator_command(tmp_dir.path());
                if let Some(opts) = bat_opts {
                    command.env("BAT_OPTS", opts);
                }
                command
                    .args(["--", "input.txt", &input])
                    .assert()
                    .success()
                    .stdout("second\nsecond\n")
                    .stderr("");
            }
        }
    }
}

#[test]
fn config_terminator_help_filenames_preserve_config_errors() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    for filename in ["--help", "-h"] {
        std::fs::write(tmp_dir.path().join(filename), "first\nsecond\n")
            .expect("can write temporary file");
    }

    for (config, code, error) in [
        (
            "--invalid-option",
            2,
            "unexpected argument '--invalid-option'",
        ),
        ("--theme='", 1, "Could not parse configuration file"),
    ] {
        std::fs::write(tmp_dir.path().join("config"), config).expect("can write config file");

        for use_bat_opts in [false, true] {
            for filename in ["--help", "-h"] {
                let mut command = config_terminator_command(tmp_dir.path());
                if use_bat_opts {
                    command.env("BAT_OPTS", config);
                }
                command
                    .args(["--", filename])
                    .assert()
                    .code(code)
                    .stdout("")
                    .stderr(predicate::str::contains(error));
            }
        }
    }
}

#[test]
fn config_terminator_escape_options_keep_working() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    std::fs::write(tmp_dir.path().join("config"), "--theme='").expect("can write config file");
    std::fs::write(tmp_dir.path().join("input.txt"), "first\nsecond\n")
        .expect("can write temporary file");

    config_terminator_command(tmp_dir.path())
        .args(["--invalid-cli-option", "--help"])
        .assert()
        .code(2)
        .stdout("")
        .stderr(predicate::str::contains(
            "unexpected argument '--invalid-cli-option'",
        ));

    for consumed_terminator in [false, true] {
        for option in [
            "--no-config",
            "--help",
            "-h",
            "--version",
            "-V",
            "--diagnostic",
            "--diagnostics",
        ] {
            let mut command = config_terminator_command(tmp_dir.path());
            if consumed_terminator {
                command.args(["--line-range", "--"]);
            }
            let assertion = command.arg(option).arg("input.txt").assert();
            match option {
                "--no-config" if consumed_terminator => {
                    assertion
                        .code(1)
                        .stdout("")
                        .stderr(predicate::str::contains("invalid digit found in string"));
                }
                "--no-config" => {
                    assertion.success().stdout("first\nsecond\n").stderr("");
                }
                _ => {
                    let expected = match option {
                        "--help" => "A cat(1) clone with syntax highlighting",
                        "-h" => "A cat(1) clone with wings",
                        "--version" | "-V" => "bat ",
                        _ => "#### Software version",
                    };
                    assertion
                        .success()
                        .stdout(predicate::str::contains(expected))
                        .stderr("");
                }
            }
        }
    }
}

#[test]
fn help_works_with_invalid_config() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    let tmp_config_path = tmp_dir.path().join("invalid-config.conf");

    // Write an invalid config file
    std::fs::write(&tmp_config_path, "--invalid-option").expect("can write config file");

    // --help should work despite invalid config
    bat_with_config()
        .env("BAT_CONFIG_PATH", tmp_config_path.to_str().unwrap())
        .arg("--help")
        .assert()
        .success()
        .stdout(predicate::str::contains(
            "A cat(1) clone with syntax highlighting",
        ));

    // -h should also work
    bat_with_config()
        .env("BAT_CONFIG_PATH", tmp_config_path.to_str().unwrap())
        .arg("-h")
        .assert()
        .success()
        .stdout(predicate::str::contains("A cat(1) clone with wings"));
}

#[test]
fn config_file_with_utf8_bom() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    let tmp_config_path = tmp_dir.path().join("config");

    for config in [
        "\u{feff}--style=numbers\r\n",
        "\u{feff}# comment\r\n--style=numbers\r\n",
    ] {
        std::fs::write(&tmp_config_path, config).expect("can write config file");

        bat_with_config()
            .env("BAT_CONFIG_PATH", tmp_config_path.to_str().unwrap())
            .arg("test.txt")
            .arg("--decorations=always")
            .assert()
            .success()
            .stdout("   1 hello world\n")
            .stderr("");
    }
}

#[test]
fn config_file_with_utf16_bom() {
    // Windows PowerShell 5.1 writes UTF-16LE with a BOM for `>` and `Out-File`
    let tmp_dir = tempdir().expect("can create temporary directory");
    let tmp_config_path = tmp_dir.path().join("config");

    for to_bytes in [u16::to_le_bytes, u16::to_be_bytes] {
        let content: Vec<u8> = "\u{feff}--style=numbers\r\n"
            .encode_utf16()
            .flat_map(to_bytes)
            .collect();
        std::fs::write(&tmp_config_path, content).expect("can write config file");

        bat_with_config()
            .env("BAT_CONFIG_PATH", tmp_config_path.to_str().unwrap())
            .arg("test.txt")
            .arg("--decorations=always")
            .assert()
            .success()
            .stdout("   1 hello world\n")
            .stderr("");
    }
}

#[test]
fn config_file_with_utf32_bom_is_skipped() {
    // UTF-32LE starts with the UTF-16LE BOM. It is not supported and must stay skipped.
    let tmp_dir = tempdir().expect("can create temporary directory");
    let tmp_config_path = tmp_dir.path().join("config");

    let content: Vec<u8> = "\u{feff}--style=numbers\r\n"
        .chars()
        .flat_map(|c| u32::from(c).to_le_bytes())
        .collect();
    std::fs::write(&tmp_config_path, content).expect("can write config file");

    bat_with_config()
        .env("BAT_CONFIG_PATH", tmp_config_path.to_str().unwrap())
        .arg("test.txt")
        .arg("--decorations=always")
        .assert()
        .success()
        .stdout(predicate::str::contains("File: test.txt"))
        .stderr("");
}

#[test]
fn help_uses_valid_config() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    let tmp_config_path = tmp_dir.path().join("valid-config.conf");

    // Write a valid config file with an invalid theme (so we can see a warning)
    std::fs::write(&tmp_config_path, "--theme=NonExistentThemeName123")
        .expect("can write config file");

    // --help should read the config file and try to use the theme
    // (we'll see a warning about unknown theme. This is the easiest way to prove the theme is read from config.)
    bat_with_config()
        .env("BAT_CONFIG_PATH", tmp_config_path.to_str().unwrap())
        .arg("--help")
        .assert()
        .success()
        .stdout(predicate::str::contains(
            "A cat(1) clone with syntax highlighting",
        ))
        .stderr(predicate::str::contains("Unknown theme"));
}

#[test]
fn version_works_with_invalid_config() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    let tmp_config_path = tmp_dir.path().join("invalid-config.conf");

    // Write an invalid config file
    std::fs::write(&tmp_config_path, "--invalid-option").expect("can write config file");

    // --version should work despite invalid config
    bat_with_config()
        .env("BAT_CONFIG_PATH", tmp_config_path.to_str().unwrap())
        .arg("--version")
        .assert()
        .success()
        .stdout(predicate::str::contains("bat "));

    // -V should also work
    bat_with_config()
        .env("BAT_CONFIG_PATH", tmp_config_path.to_str().unwrap())
        .arg("-V")
        .assert()
        .success()
        .stdout(predicate::str::contains("bat "));
}

#[test]
fn diagnostic_works_with_invalid_config() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    let tmp_config_path = tmp_dir.path().join("invalid-config.conf");

    // Write an invalid config file
    std::fs::write(&tmp_config_path, "--invalid-option").expect("can write config file");

    // --diagnostic should work despite invalid config
    bat_with_config()
        .env("BAT_CONFIG_PATH", tmp_config_path.to_str().unwrap())
        .arg("--diagnostic")
        .assert()
        .success()
        .stdout(predicate::str::contains("#### Software version"));

    // --diagnostics (alias) should also work
    bat_with_config()
        .env("BAT_CONFIG_PATH", tmp_config_path.to_str().unwrap())
        .arg("--diagnostics")
        .assert()
        .success()
        .stdout(predicate::str::contains("#### Software version"));
}

fn info_flags_command(tmp_dir: &Path) -> assert_cmd::Command {
    let mut command = bat_with_config();
    command
        .current_dir(tmp_dir)
        .env("BAT_CONFIG_PATH", tmp_dir.join("config"))
        .env("BAT_CONFIG_DIR", tmp_dir)
        .env("BAT_CACHE_PATH", tmp_dir.join("cache"));
    command
}

fn assert_info_flags_work(tmp_dir: &Path, envs: &[(&str, &str)]) {
    let config = tmp_dir.join("config");
    let cases = [
        (vec!["--config-file"], config.display().to_string()),
        (vec!["--config-dir"], tmp_dir.display().to_string()),
        (
            vec!["--cache-dir"],
            tmp_dir.join("cache").display().to_string(),
        ),
        (vec!["--acknowledgements"], "bat-developers".to_string()),
        (vec!["--diagnostic"], "#### Software version".to_string()),
        (
            vec!["--generate-config-file"],
            "A config file already exists at:".to_string(),
        ),
    ];
    #[cfg(feature = "application")]
    let cases = cases
        .into_iter()
        .chain([(vec!["--completion", "bash"], "_bat".to_string())]);

    for (args, expected) in cases {
        let mut command = info_flags_command(tmp_dir);
        command.envs(envs.iter().copied());
        command.args(&args);
        if args.first() == Some(&"--generate-config-file") {
            command.write_stdin("n\n");
        }
        command
            .assert()
            .success()
            .stdout(predicate::str::contains(expected))
            .stderr("");
    }
}

#[test]
fn info_flags_work_with_invalid_config() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    let config = tmp_dir.path().join("config");

    for config_content in [
        "--definitely-not-an-option\n",
        "--theme='\n",
        "--line-range=abc\n",
    ] {
        std::fs::write(&config, config_content).expect("can write config file");
        assert_info_flags_work(tmp_dir.path(), &[]);
    }
}

#[test]
fn help_and_info_flags_work_with_invalid_option_env() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    let config = tmp_dir.path().join("config");
    std::fs::write(&config, "").expect("can write config file");

    for env in [
        ("BAT_STYLE", "bogus"),
        ("BAT_TABS", "bogus"),
        ("BAT_WIDTH", "bogus"),
        ("BAT_PAGING", "bogus"),
        ("BAT_OPTS", "--definitely-not-an-option"),
        ("BAT_OPTS", "--theme='"),
    ] {
        for (arg, expected) in [
            ("--help", "A cat(1) clone with syntax highlighting"),
            ("-h", "A cat(1) clone with wings"),
        ] {
            info_flags_command(tmp_dir.path())
                .env(env.0, env.1)
                .arg(arg)
                .assert()
                .success()
                .stdout(predicate::str::contains(expected))
                .stderr("");
        }
        assert_info_flags_work(tmp_dir.path(), &[env]);
    }
}

#[test]
fn no_config_still_applies_option_env_vars() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    let config = tmp_dir.path().join("config");
    std::fs::write(&config, "--definitely-not-an-option\n").expect("can write config file");

    // --no-config skips the invalid config file, but BAT_* options still apply
    bat_with_config()
        .current_dir(tmp_dir.path())
        .env("BAT_CONFIG_PATH", &config)
        .env("BAT_STYLE", "header")
        .args([
            "--no-config",
            "--decorations=always",
            "--color=never",
            "--paging=never",
            "--file-name=test.txt",
        ])
        .write_stdin("hello\n")
        .assert()
        .success()
        .stdout("File: test.txt\nhello\n")
        .stderr("");

    // An invalid BAT_* option is still rejected for normal output with --no-config
    bat_with_config()
        .current_dir(tmp_dir.path())
        .env("BAT_CONFIG_PATH", &config)
        .env("BAT_STYLE", "bogus")
        .args(["--no-config", "--color=never", "--paging=never"])
        .write_stdin("hello\n")
        .assert()
        .code(2)
        .stdout("")
        .stderr(predicate::str::contains("Unknown style 'bogus'"));
}

#[test]
fn config_location_test() {
    bat_with_config()
        .env("BAT_CONFIG_PATH", "bat.conf")
        .arg("--config-file")
        .assert()
        .success()
        .stdout("bat.conf\n");

    bat_with_config()
        .env("BAT_CONFIG_PATH", "not-existing.conf")
        .arg("--config-file")
        .assert()
        .success()
        .stdout("not-existing.conf\n");
}

#[test]
fn config_location_when_generating() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    let tmp_config_path = tmp_dir.path().join("should-be-created.conf");

    // Create the file with bat
    bat_with_config()
        .env("BAT_CONFIG_PATH", tmp_config_path.to_str().unwrap())
        .arg("--generate-config-file")
        .assert()
        .success()
        .stdout(
            predicate::str::is_match("Success! Config file written to .*should-be-created.conf\n")
                .unwrap(),
        );

    // Now we expect the file to exist. If it exists, we assume contents are correct
    assert!(tmp_config_path.exists());
}

#[test]
fn config_location_from_bat_config_dir_variable() {
    bat_with_config()
        .env("BAT_CONFIG_DIR", "conf/")
        .arg("--config-file")
        .assert()
        .success()
        .stdout(predicate::str::is_match("conf/config\n").unwrap());
}

#[test]
fn empty_directory_env_vars_are_ignored() {
    for (key, flag) in [
        ("BAT_CONFIG_DIR", "--config-dir"),
        ("BAT_CACHE_PATH", "--cache-dir"),
    ] {
        let default_dir = bat_with_config().arg(flag).output().unwrap().stdout;

        bat_with_config()
            .env(key, "")
            .arg(flag)
            .assert()
            .success()
            .stdout(default_dir);
    }
}

#[test]
#[serial]
fn config_read_arguments_from_file() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat_with_config()
            .env("BAT_CONFIG_PATH", get_config())
            .arg("test.txt")
            .assert()
            .success()
            .stdout(predicate::str::contains("dummy-pager-from-config\n").normalize());
    });
}

#[test]
fn cache_clear() {
    let src_dir = "cache_source";
    let tmp_dir = tempdir().expect("can create temporary directory");
    let themes_filename = "themes.bin";
    let syntaxes_filename = "syntaxes.bin";
    let metadata_filename = "metadata.yaml";
    [themes_filename, syntaxes_filename, metadata_filename]
        .iter()
        .map(|filename| {
            let fp = tmp_dir.path().join(filename);
            std::fs::write(fp, "dummy content\n").expect("can write temporary file");
        })
        .count();

    // Clear the targeted cache
    // Include the BAT_CONFIG_PATH and BAT_THEME environment variables to ensure that
    // options loaded from a config or the environment are not inserted
    // before the cache subcommand, which would break it.
    bat_with_config()
        .current_dir(Path::new(EXAMPLES_DIR).join(src_dir))
        .env("BAT_CONFIG_PATH", "bat.conf")
        .env("BAT_THEME", "1337")
        .arg("cache")
        .arg("--clear")
        .arg("--source")
        .arg(".")
        .arg("--target")
        .arg(tmp_dir.path().to_str().unwrap())
        .assert()
        .success()
        .stdout(
            predicate::str::is_match(
                "Clearing theme set cache ... okay
Clearing syntax set cache ... okay
Clearing metadata file ... okay",
            )
            .unwrap(),
        );

    // We expect these files to be removed
    assert!(!tmp_dir.path().join(themes_filename).exists());
    assert!(!tmp_dir.path().join(syntaxes_filename).exists());
    assert!(!tmp_dir.path().join(metadata_filename).exists());
}

#[test]
fn cache_build_blank() {
    let src_dir = "cache_source";
    let tmp_dir = tempdir().expect("can create temporary directory");
    let tmp_themes_path = tmp_dir.path().join("themes.bin");
    let tmp_syntaxes_path = tmp_dir.path().join("syntaxes.bin");
    let tmp_acknowledgements_path = tmp_dir.path().join("acknowledgements.bin");
    let tmp_metadata_path = tmp_dir.path().join("metadata.yaml");

    // Build the cache
    // Include the BAT_CONFIG_PATH and BAT_THEME environment variables to ensure that
    // options loaded from a config or the environment are not inserted
    // before the cache subcommand, which would break it.
    bat_with_config()
        .current_dir(Path::new(EXAMPLES_DIR).join(src_dir))
        .env("BAT_CONFIG_PATH", "bat.conf")
        .env("BAT_THEME", "1337")
        .arg("cache")
        .arg("--build")
        .arg("--blank")
        .arg("--source")
        .arg(".")
        .arg("--target")
        .arg(tmp_dir.path().to_str().unwrap())
        .arg("--acknowledgements")
        .assert()
        .success()
        .stdout(
            predicate::str::is_match(
                "Writing theme set to .*[/\\\\]themes.bin ... okay
Writing syntax set to .*[/\\\\]syntaxes.bin ... okay
Writing acknowledgements to .*[/\\\\]acknowledgements.bin ... okay
Writing metadata to folder .* ... okay",
            )
            .unwrap(),
        );

    // Now we expect the files to exist. If they exist, we assume contents are correct
    assert!(tmp_themes_path.exists());
    assert!(tmp_syntaxes_path.exists());
    assert!(tmp_acknowledgements_path.exists());
    assert!(tmp_metadata_path.exists());
}

#[test]
fn cache_build() {
    let src_dir = "cache_source";
    let tmp_dir = tempdir().expect("can create temporary directory");
    let tmp_themes_path = tmp_dir.path().join("themes.bin");
    let tmp_syntaxes_path = tmp_dir.path().join("syntaxes.bin");
    let tmp_acknowledgements_path = tmp_dir.path().join("acknowledgements.bin");
    let tmp_metadata_path = tmp_dir.path().join("metadata.yaml");

    // Build the cache
    // Include the BAT_CONFIG_PATH and BAT_THEME environment variables to ensure that
    // options loaded from a config or the environment are not inserted
    // before the cache subcommand, which would break it.
    bat_with_config()
        .current_dir(Path::new(EXAMPLES_DIR).join(src_dir))
        .env("BAT_CONFIG_PATH", "bat.conf")
        .env("BAT_THEME", "1337")
        .arg("cache")
        .arg("--build")
        // removed --blank
        .arg("--source")
        .arg(".")
        .arg("--target")
        .arg(tmp_dir.path().to_str().unwrap())
        .arg("--acknowledgements")
        .assert()
        .success()
        .stdout(
            predicate::str::is_match(
                "Writing theme set to .*[/\\\\]themes.bin ... okay\nWriting syntax set to .*[/\\\\]syntaxes.bin ... okay\nWriting acknowledgements to .*[/\\\\]acknowledgements.bin ... okay\nWriting metadata to folder .* ... okay",
            )
            .unwrap(),
        )
        .stdout(predicate::str::contains("Some referenced contexts could not be found!").not())
        ;

    // Now we expect the files to exist. If they exist, we assume contents are correct
    assert!(tmp_themes_path.exists());
    assert!(tmp_syntaxes_path.exists());
    assert!(tmp_acknowledgements_path.exists());
    assert!(tmp_metadata_path.exists());
}

#[test]
fn cache_auto_build_on_first_run() {
    // Custom themes/syntaxes are picked up automatically on first run (see #4017):
    // if the config directory contains sources but no cache exists yet, bat
    // builds the cache instead of silently using the integrated assets.
    let config_dir = tempdir().expect("can create temporary config directory");
    let cache_dir = tempdir().expect("can create temporary cache directory");

    std::fs::create_dir_all(config_dir.path().join("themes/example"))
        .expect("can create themes directory");
    std::fs::copy(
        Path::new(EXAMPLES_DIR).join("cache_source/themes/example.tmTheme"),
        config_dir.path().join("themes/example/example.tmTheme"),
    )
    .expect("can copy example theme");
    std::fs::create_dir_all(config_dir.path().join("syntaxes/c"))
        .expect("can create syntaxes directory");
    std::fs::copy(
        Path::new(EXAMPLES_DIR).join("cache_source/syntaxes/c.sublime-syntax"),
        config_dir.path().join("syntaxes/c/c.sublime-syntax"),
    )
    .expect("can copy example syntax");

    bat_with_config()
        .env("BAT_CONFIG_DIR", config_dir.path())
        .env("BAT_CACHE_PATH", cache_dir.path())
        .arg("--no-config")
        .arg("--paging=never")
        .arg("--color=never")
        .arg("--list-themes")
        .assert()
        .success()
        .stderr(predicate::str::contains("building cache"))
        .stdout(predicate::str::contains("example"));

    assert!(cache_dir.path().join("themes.bin").exists());
    assert!(cache_dir.path().join("syntaxes.bin").exists());
    assert!(cache_dir.path().join("metadata.yaml").exists());
}

#[test]
fn cache_auto_build_plain_output_clean_stdout() {
    let config_dir = tempdir().expect("can create temporary config directory");
    let cache_dir = tempdir().expect("can create temporary cache directory");
    let input_dir = tempdir().expect("can create temporary input directory");
    let input_path = input_dir.path().join("hello.txt");

    std::fs::create_dir_all(config_dir.path().join("themes")).expect("can create themes directory");
    std::fs::copy(
        Path::new(EXAMPLES_DIR).join("cache_source/themes/example.tmTheme"),
        config_dir.path().join("themes/example.tmTheme"),
    )
    .expect("can copy example theme");
    std::fs::write(&input_path, "hello\n").expect("can write input file");

    bat_with_config()
        .env("BAT_CONFIG_DIR", config_dir.path())
        .env("BAT_CACHE_PATH", cache_dir.path())
        .arg("--no-config")
        .arg("--paging=never")
        .arg("--color=never")
        .arg(input_path.to_str().expect("input path is valid utf-8"))
        .assert()
        .success()
        .stdout("hello\n")
        .stdout(predicate::str::contains("Writing").not())
        .stdout(predicate::str::contains("No syntaxes").not())
        .stdout(predicate::str::contains("No themes").not())
        .stderr(predicate::str::contains("building cache"))
        .stderr(predicate::str::contains("Writing"));
}

#[test]
fn cache_no_auto_build_with_no_custom_assets() {
    // `--no-custom-assets` opts out of the automatic cache build (see #4017).
    let config_dir = tempdir().expect("can create temporary config directory");
    let cache_dir = tempdir().expect("can create temporary cache directory");

    std::fs::create_dir_all(config_dir.path().join("themes")).expect("can create themes directory");
    std::fs::copy(
        Path::new(EXAMPLES_DIR).join("cache_source/themes/example.tmTheme"),
        config_dir.path().join("themes/example.tmTheme"),
    )
    .expect("can copy example theme");

    bat_with_config()
        .env("BAT_CONFIG_DIR", config_dir.path())
        .env("BAT_CACHE_PATH", cache_dir.path())
        .arg("--no-config")
        .arg("--no-custom-assets")
        .arg("--paging=never")
        .arg("--color=never")
        .arg("--list-themes")
        .assert()
        .success()
        .stderr(predicate::str::contains("building cache").not())
        .stdout(predicate::str::contains("example").not());

    assert!(!cache_dir.path().join("themes.bin").exists());
    assert!(!cache_dir.path().join("metadata.yaml").exists());
}

#[test]
fn cache_incompatible_metadata_ignored_with_no_custom_assets() {
    let config_dir = tempdir().expect("can create temporary config directory");
    let cache_dir = tempdir().expect("can create temporary cache directory");

    std::fs::write(
        cache_dir.path().join("metadata.yaml"),
        "bat_version: \"0.0.0\"\n",
    )
    .expect("can write incompatible metadata.yaml");

    bat_with_config()
        .env("BAT_CONFIG_DIR", config_dir.path())
        .env("BAT_CACHE_PATH", cache_dir.path())
        .arg("--no-config")
        .arg("test.txt")
        .assert()
        .failure()
        .stderr(predicate::str::contains(
            "not compatible with this version of bat",
        ));

    bat_with_config()
        .env("BAT_CONFIG_DIR", config_dir.path())
        .env("BAT_CACHE_PATH", cache_dir.path())
        .arg("--no-config")
        .arg("--no-custom-assets")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n");
}

#[test]
fn cache_malformed_metadata_ignored_with_no_custom_assets() {
    let config_dir = tempdir().expect("can create temporary config directory");
    let cache_dir = tempdir().expect("can create temporary cache directory");

    std::fs::write(cache_dir.path().join("metadata.yaml"), "bat_version: [\n")
        .expect("can write malformed metadata.yaml");

    bat_with_config()
        .env("BAT_CONFIG_DIR", config_dir.path())
        .env("BAT_CACHE_PATH", cache_dir.path())
        .arg("--no-config")
        .arg("test.txt")
        .assert()
        .failure();

    bat_with_config()
        .env("BAT_CONFIG_DIR", config_dir.path())
        .env("BAT_CACHE_PATH", cache_dir.path())
        .arg("--no-config")
        .arg("--no-custom-assets")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n");
}

#[test]
fn utf16() {
    // The output will be converted to UTF-8 with the leading UTF-16
    // BOM removed. This behavior is wanted in interactive mode as
    // some terminals seem to display the BOM character as a space,
    // and it also breaks syntax highlighting.
    bat()
        .arg("--plain")
        .arg("--decorations=always")
        .arg("test_UTF-16LE.txt")
        .assert()
        .success()
        .stdout("hello world\n");

    bat()
        .arg("--plain")
        .arg("--decorations=always")
        .arg("test_UTF-16BE.txt")
        .assert()
        .success()
        .stdout("hello world\nthis is a test\n");
}

#[test]
fn utf16le() {
    bat()
        .arg("--decorations=always")
        .arg("--style=numbers")
        .arg("--color=never")
        .arg("test_UTF-16LE-complicated.txt")
        .assert()
        .success()
        .stdout("   1 上一伊刀\n   2 foo bar\n   3 hello world\n");
}

#[test]
fn utf16be() {
    bat()
        .arg("--decorations=always")
        .arg("--style=numbers")
        .arg("--color=never")
        .arg("test_UTF-16BE-complicated.txt")
        .assert()
        .success()
        .stdout("   1 上一伊刀\n   2 foo bar\n   3 hello world\n");
}

#[test]
fn utf16_unaligned_newline_bytes_preserve_text_and_ranges() {
    for (content, expected, range, selected) in [
        (
            b"\xFF\xFE\x85\x0A\x00\x25\x0A\x00\
                \x6E\x00\x65\x00\x78\x00\x74\x00\x0A\x00"
                .as_slice(),
            "   1 અ─\n   2 next\n",
            "--line-range=2",
            "   2 next\n",
        ),
        (
            b"\xFE\xFF\x4E\x0A\x00\x0A\x25\x00\x0A\x85\x00\x0A\
                \x00\x6E\x00\x65\x00\x78\x00\x74\x00\x0A"
                .as_slice(),
            "   1 上\n   2 ─અ\n   3 next\n",
            "--line-range=3",
            "   3 next\n",
        ),
    ] {
        for (range, output) in [(None, expected), (Some(range), selected)] {
            let mut command = bat();
            command.args([
                "--decorations=always",
                "--style=numbers",
                "--color=never",
                "--paging=never",
                "--wrap=never",
                "--terminal-width=40",
                "--language=txt",
            ]);
            if let Some(range) = range {
                command.arg(range);
            }
            command
                .write_stdin(content)
                .assert()
                .success()
                .stdout(output)
                .stderr("");
        }
    }
}

#[test]
fn utf16be_first_line_not_merged_with_second() {
    // The first line of a UTF-16BE file must not swallow the second line
    bat()
        .arg("--decorations=always")
        .arg("--style=numbers")
        .arg("--color=never")
        .arg("test_UTF-16BE.txt")
        .assert()
        .success()
        .stdout("   1 hello world\n   2 this is a test\n");
}

// Regression test for https://github.com/sharkdp/bat/issues/1922
#[test]
fn bom_not_stripped_in_loop_through_mode() {
    bat()
        .arg("--plain")
        .arg("--decorations=never")
        .arg("--color=never")
        .arg("test_BOM.txt")
        .assert()
        .success()
        .stdout("\u{feff}hello world\n");
}

// Regression test for https://github.com/sharkdp/bat/issues/1922
#[test]
fn bom_stripped_when_colored_output() {
    bat()
        .arg("--color=always")
        .arg("--decorations=never")
        .arg("test_BOM.txt")
        .assert()
        .success()
        .stdout(
            predicate::str::is_match("\u{1b}\\[38;5;[0-9]{3}mhello world\u{1b}\\[0m\n").unwrap(),
        );
}

// Regression test for https://github.com/sharkdp/bat/issues/1922
#[test]
fn bom_stripped_when_no_color_and_not_loop_through() {
    bat()
        .arg("--color=never")
        .arg("--decorations=always")
        .arg("--style=numbers,grid,header")
        .arg("--terminal-width=80")
        .arg("test_BOM.txt")
        .assert()
        .success()
        .stdout(
            "\
─────┬──────────────────────────────────────────────────────────────────────────
     │ File: test_BOM.txt
─────┼──────────────────────────────────────────────────────────────────────────
   1 │ hello world
─────┴──────────────────────────────────────────────────────────────────────────
",
        );
}

// Regression test for https://github.com/sharkdp/bat/issues/2541
#[test]
fn no_broken_osc_emit_with_line_wrapping() {
    bat()
        .arg("--color=always")
        .arg("--decorations=never")
        .arg("--wrap=character")
        .arg("--terminal-width=40")
        .arg("regression_tests/issue_2541.txt")
        .assert()
        .success()
        .stdout(predicate::function(|s: &str| s.lines().count() == 1));
}

#[test]
fn can_print_file_named_cache() {
    bat_with_config()
        .arg("cache")
        .assert()
        .success()
        .stdout("test\n")
        .stderr("");
}

#[test]
fn can_print_file_named_cache_with_additional_argument() {
    bat_with_config()
        .arg("cache")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("test\nhello world\n")
        .stderr("");
}

fn assert_file_named_cache_keeps_config(input: &str) {
    let tmp_dir = tempdir().expect("can create temporary directory");
    std::fs::write(tmp_dir.path().join("cache"), "first\nsecond\n")
        .expect("can write temporary file");

    for bat_opts in [None, Some("--line-range=2:2")] {
        let config = if bat_opts.is_some() {
            ""
        } else {
            "--line-range=2:2"
        };
        std::fs::write(tmp_dir.path().join("config"), config).expect("can write config file");

        let mut command = bat_with_config();
        command
            .current_dir(tmp_dir.path())
            .env("BAT_CONFIG_PATH", tmp_dir.path().join("config"))
            .env("BAT_CONFIG_DIR", tmp_dir.path())
            .env("BAT_CACHE_PATH", tmp_dir.path().join("cache-unused"));
        if let Some(opts) = bat_opts {
            command.env("BAT_OPTS", opts);
        }
        command
            .args([input, "--paging=never", "--color=never", "--style=plain"])
            .assert()
            .success()
            .stdout("second\n")
            .stderr("");
    }
}

#[test]
fn file_named_cache_keeps_config_and_bat_opts() {
    assert_file_named_cache_keeps_config("cache");
}

#[test]
fn file_named_cache_with_path_keeps_config_and_bat_opts() {
    assert_file_named_cache_keeps_config("./cache");
}

#[test]
fn can_print_file_starting_with_cache() {
    bat_with_config()
        .arg("cache.c")
        .assert()
        .success()
        .stdout("test\n")
        .stderr("");
}

#[test]
fn does_not_print_unwanted_file_named_cache() {
    bat_with_config().arg("cach").assert().failure();
}

#[test]
fn accepts_no_custom_assets_arg() {
    // Just make sure --no-custom-assets is considered a valid arg
    // Don't bother to actually verify that it works
    bat()
        .arg("--no-custom-assets")
        .arg("test.txt")
        .assert()
        .success();
}

#[test]
fn unicode_wrap() {
    bat_with_config()
        .arg("unicode-wrap.txt")
        .arg("--style=numbers,snip")
        .arg("--decorations=always")
        .arg("--terminal-width=40")
        .assert()
        .success()
        .stdout(
            "   1 ビタミンA  ビタミンD  ビタミンE  ビ
     タミンK  ビタミンB1  ビタミンB2  ナ
     イアシン  パントテン酸  ビタミンB6 
      ビタミンB12  葉酸  ビオチン  ビタ
     ミンC
   2 
   3 고양이 고양이 고양이 고양이 고양이 
     고양이 고양이 고양이 고양이 고양이 
     고양이 고양이 고양이 고양이 고양이 
     고양이 고양이 고양이 고양이 고양이 
     고양이 고양이 고양이 고양이 고양이 
     고양이 고양이 고양이 고양이 고양이 
     고양이 고양이 고양이 고양이 고양이 
     고양이 고양이 고양이 고양이 고양이 
     고양이
   4 
   5 1 บวก 2 บวก 3 บวก 4 บวก 5 บวก 6 บวก
      7 บวก 8 บวก 9 บวก 10 บวก 11 บวก 12
      บวก 13 บวก 14 บวก 15 บวก 16 บวก 17
      บวก 18 บวก 19 บวก 20
   6 
   7 Бельгия Болгария Чехия Дания Герман
     ия Эстония Ирландия Греция Испания 
     Франция Хорватия Италия Кипр Латвия
      Литва Люксембург Венгрия Мальта Ни
     дерланды Австрия Польша Португалия 
     Румыния Словения Словакия Финляндия
      Швеция Великобритания
",
        );
}

#[test]
fn unicode_emoji_wrap() {
    for (style, width, first, continuation) in
        [("plain", "10", "", ""), ("numbers", "15", "   1 ", "     ")]
    {
        for emoji in ["👩\u{200d}💻", "👍🏽", "🇬🇧"] {
            for (input, expected) in [
                (
                    format!("1234567{emoji}\n"),
                    format!("{first}1234567{emoji}\n"),
                ),
                (
                    format!("123456789{emoji}X\n"),
                    format!("{first}123456789\n{continuation}{emoji}X\n"),
                ),
                (
                    format!("123456{emoji}AB\n"),
                    format!("{first}123456{emoji}AB\n"),
                ),
            ] {
                bat()
                    .args([
                        "--no-custom-assets",
                        "--paging=never",
                        "--color=never",
                        "--decorations=always",
                        "--wrap=character",
                        "--language=txt",
                        "--style",
                        style,
                        "--terminal-width",
                        width,
                    ])
                    .write_stdin(input)
                    .assert()
                    .success()
                    .stdout(expected)
                    .stderr("");
            }
        }
    }
}

#[test]
fn unicode_emoji_wrap_with_syntax_highlighting() {
    for (language, input, fragment, lines) in [
        ("rs", "//12345👩\u{200d}💻\n", "12345👩\u{200d}💻", 1),
        ("json", "\"12345678🇬🇧X\"\n", "🇬🇧X", 2),
    ] {
        bat()
            .args([
                "--no-custom-assets",
                "--paging=never",
                "--color=always",
                "--decorations=always",
                "--style=plain",
                "--wrap=character",
                "--terminal-width=10",
                "--theme=Monokai Extended",
                "--language",
                language,
            ])
            .write_stdin(input)
            .assert()
            .success()
            .stdout(predicate::str::contains("\x1b["))
            .stdout(predicate::str::contains(fragment))
            .stdout(predicate::function(move |s: &str| {
                s.lines().count() == lines
            }))
            .stderr("");
    }
}

#[test]
fn unicode_emoji_word_wrap_remainder() {
    bat()
        .args([
            "--no-custom-assets",
            "--paging=never",
            "--color=never",
            "--decorations=always",
            "--style=plain",
            "--wrap=word",
            "--terminal-width=10",
            "--language=txt",
        ])
        .write_stdin("123456 👩\u{200d}💻abcdEFGHIJ\n")
        .assert()
        .success()
        .stdout("123456\n👩\u{200d}💻abcdEFGH\nIJ\n")
        .stderr("");
}

#[test]
fn snip() {
    bat()
        .arg("multiline.txt")
        .arg("--style=numbers,snip")
        .arg("--decorations=always")
        .arg("--line-range=1:2")
        .arg("--line-range=4:")
        .arg("--terminal-width=80")
        .assert()
        .success()
        .stdout(
            "   1 line 1
   2 line 2
 ...─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ 8< ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─ ─
   4 line 4
   5 line 5
   6 line 6
   7 line 7
   8 line 8
   9 line 9
  10 line 10
",
        );
}

#[test]
fn empty_file_leads_to_empty_output_with_grid_enabled() {
    bat()
        .arg("empty.txt")
        .arg("--style=grid")
        .arg("--decorations=always")
        .arg("--terminal-width=80")
        .assert()
        .success()
        .stdout("");
}

#[test]
fn empty_file_with_show_all_or_binary_as_text_has_no_orphan_grid_footer() {
    for flag in ["--show-all", "--binary=as-text"] {
        bat()
            .arg("empty.txt")
            .arg("--style=grid")
            .arg("--decorations=always")
            .arg("--terminal-width=20")
            .arg(flag)
            .assert()
            .success()
            .stdout("");
    }
}

#[test]
fn empty_file_with_show_all_or_binary_as_text_closes_default_header_grid() {
    let expected = "\
─────┬──────────────────────────────────
     │ File: empty.txt   <EMPTY>
─────┴──────────────────────────────────
";
    for flag in ["--show-all", "--binary=as-text"] {
        bat()
            .arg("empty.txt")
            .arg("--style=default")
            .arg("--decorations=always")
            .arg("--terminal-width=40")
            .arg(flag)
            .assert()
            .success()
            .stdout(expected);
    }
}

#[test]
fn nonempty_binary_with_show_all_or_binary_as_text_still_prints_body_grid() {
    for flag in ["--show-all", "--binary=as-text"] {
        let output = bat()
            .arg("--style=default")
            .arg("--decorations=always")
            .arg("--terminal-width=30")
            .arg("--file-name=bin.dat")
            .arg(flag)
            .write_stdin(&b"\x00abc\n"[..])
            .assert()
            .success()
            .get_output()
            .stdout
            .clone();
        let stdout = from_utf8(&output).expect("output is valid utf-8");
        assert!(
            stdout.contains("─────┼"),
            "expected body separator for {flag}: {stdout}"
        );
        assert!(
            stdout.contains("─────┴"),
            "expected bottom border for {flag}: {stdout}"
        );
    }
}

#[test]
fn empty_file_leads_to_empty_output_with_rule_enabled() {
    bat()
        .arg("empty.txt")
        .arg("--style=rule")
        .arg("--decorations=always")
        .arg("--terminal-width=80")
        .assert()
        .success()
        .stdout("");
}

#[test]
fn header_basic() {
    bat()
        .arg("test.txt")
        .arg("--decorations=always")
        .arg("--style=header")
        .arg("-r=0:0")
        .arg("--file-name=foo")
        .assert()
        .success()
        .stdout("File: foo\n")
        .stderr("");
}

#[test]
fn header_full_basic() {
    bat()
        .arg("test.txt")
        .arg("--decorations=always")
        .arg("--style=header-filename,header-filesize")
        .arg("-r=0:0")
        .arg("--file-name=foo")
        .assert()
        .success()
        .stdout("File: foo\nSize: 12 B\n")
        .stderr("");
}

#[test]
fn header_env_basic() {
    bat_with_config()
        .env("BAT_STYLE", "header-filename,header-filesize")
        .arg("test.txt")
        .arg("--decorations=always")
        .arg("-r=0:0")
        .arg("--file-name=foo")
        .assert()
        .success()
        .stdout("File: foo\nSize: 12 B\n")
        .stderr("");
}

#[test]
fn header_arg_overrides_env() {
    bat_with_config()
        .env("BAT_STYLE", "header-filesize")
        .arg("test.txt")
        .arg("--decorations=always")
        .arg("--style=header-filename")
        .arg("-r=0:0")
        .arg("--file-name=foo")
        .assert()
        .success()
        .stdout("File: foo\n")
        .stderr("");
}

#[test]
fn header_binary() {
    bat()
        .arg("test.binary")
        .arg("--decorations=always")
        .arg("--style=header")
        .arg("-r=0:0")
        .arg("--file-name=foo")
        .assert()
        .success()
        .stdout("File: foo   <BINARY>\n")
        .stderr("");
}

// Regression test for https://github.com/sharkdp/bat/issues/3554
#[test]
fn header_binary_with_null_after_first_line() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    let tmp_path = tmp_dir.path().join("encrypted.gpg");
    std::fs::write(&tmp_path, b"packet-header\npayload\0bytes\n")
        .expect("can write temporary file");

    bat()
        .arg(&tmp_path)
        .arg("--decorations=always")
        .arg("--style=header")
        .arg("--line-range=0:0")
        .arg("--file-name=encrypted.gpg")
        .assert()
        .success()
        .stdout("File: encrypted.gpg   <BINARY>\n")
        .stderr("");
}

#[test]
fn header_zip_file_is_binary() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    let tmp_path = tmp_dir.path().join("test.zip");
    std::fs::write(&tmp_path, b"PK\x03\x04hello").expect("can write temporary file");

    bat()
        .arg(&tmp_path)
        .arg("--decorations=always")
        .arg("--style=header")
        .arg("-r=0:0")
        .arg("--file-name=test.zip")
        .assert()
        .success()
        .stdout("File: test.zip   <BINARY>\n")
        .stderr("");
}

#[test]
fn header_full_binary() {
    bat()
        .arg("test.binary")
        .arg("--decorations=always")
        .arg("--style=header-filename,header-filesize")
        .arg("-r=0:0")
        .arg("--file-name=foo")
        .assert()
        .success()
        .stdout("File: foo   <BINARY>\nSize: 4 B\n")
        .stderr("");
}

#[test]
#[cfg(not(feature = "git"))]
fn header_narrow_terminal() {
    bat()
        .arg("--terminal-width=30")
        .arg("--decorations=always")
        .arg("this-file-path-is-really-long-and-would-have-broken-the-layout-of-the-header.txt")
        .assert()
        .success()
        .stdout(
            "\
─────┬────────────────────────
     │ File: this-file-path-is
     │ -really-long-and-would-
     │ have-broken-the-layout-
     │ of-the-header.txt
─────┼────────────────────────
   1 │ The header is not broke
     │ n
─────┴────────────────────────
",
        )
        .stderr("");
}

#[test]
fn header_very_narrow_terminal() {
    bat()
        .arg("--terminal-width=10")
        .arg("--decorations=always")
        .arg("this-file-path-is-really-long-and-would-have-broken-the-layout-of-the-header.txt")
        .assert()
        .success()
        .stdout(
            "\
──────────
File: this
-file-path
-is-really
-long-and-
would-have
-broken-th
e-layout-o
f-the-head
er.txt
──────────
The header
 is not br
oken
──────────
",
        )
        .stderr("");
}

#[test]
fn header_narrow_terminal_with_multibyte_chars() {
    bat()
        .arg("--terminal-width=30")
        .arg("--decorations=always")
        .arg("test.A—B가")
        .assert()
        .success()
        .stderr("");
}

#[test]
#[cfg(feature = "git")] // Expected output assumes git is enabled
fn header_default() {
    bat()
        .arg("--paging=never")
        .arg("--color=never")
        .arg("--terminal-width=80")
        .arg("--wrap=never")
        .arg("--decorations=always")
        .arg("--style=default")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout(
            "\
─────┬──────────────────────────────────────────────────────────────────────────
     │ File: single-line.txt
─────┼──────────────────────────────────────────────────────────────────────────
   1 │ Single Line
─────┴──────────────────────────────────────────────────────────────────────────
",
        )
        .stderr("");
}

#[test]
#[cfg(feature = "git")] // Expected output assumes git is enabled
fn header_default_is_default() {
    bat()
        .arg("--paging=never")
        .arg("--color=never")
        .arg("--terminal-width=80")
        .arg("--wrap=never")
        .arg("--decorations=always")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout(
            "\
─────┬──────────────────────────────────────────────────────────────────────────
     │ File: single-line.txt
─────┼──────────────────────────────────────────────────────────────────────────
   1 │ Single Line
─────┴──────────────────────────────────────────────────────────────────────────
",
        )
        .stderr("");
}

#[test]
#[cfg(feature = "git")] // Expected output assumes git is enabled
                        // Make sure indent isn't printed if there's no changes
fn header_and_changes_only() {
    bat()
        .arg("--style=header-filename,changes")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout("File: single-line.txt\nSingle Line\n")
        .stderr("");
}

#[test]
fn filename_stdin() {
    bat()
        .arg("--decorations=always")
        .arg("--style=header")
        .arg("-r=0:0")
        .arg("-")
        .write_stdin("stdin\n")
        .arg("--file-name=foo")
        .assert()
        .success()
        .stdout("File: foo\n")
        .stderr("");
}

#[test]
fn filename_stdin_binary() {
    let vec = vec![0; 1];
    bat_with_config()
        .arg("--decorations=always")
        .arg("--style=header")
        .write_stdin(vec)
        .arg("--file-name=foo")
        .assert()
        .success()
        .stdout("File: foo   <BINARY>\n")
        .stderr("");
}

#[test]
fn filename_multiple_ok() {
    bat()
        .arg("--decorations=always")
        .arg("--style=header")
        .arg("-r=0:0")
        .arg("test.txt")
        .arg("--file-name=foo")
        .arg("single-line.txt")
        .arg("--file-name=bar")
        .assert()
        .success()
        .stdout("File: foo\n\nFile: bar\n")
        .stderr("");
}

#[test]
fn filename_multiple_err() {
    bat()
        .arg("--decorations=always")
        .arg("--style=header")
        .arg("-r=0:0")
        .arg("test.txt")
        .arg("--file-name=foo")
        .arg("single-line.txt")
        .assert()
        .failure();
}

#[test]
fn header_padding() {
    bat()
        .arg("--decorations=always")
        .arg("--style=header")
        .arg("test.txt")
        .arg("single-line.txt")
        .assert()
        .stdout("File: test.txt\nhello world\n\nFile: single-line.txt\nSingle Line\n")
        .stderr("");
}

#[test]
fn header_full_padding() {
    bat()
        .arg("--decorations=always")
        .arg("--style=header-filename,header-filesize")
        .arg("test.txt")
        .arg("single-line.txt")
        .assert()
        .stdout("File: test.txt\nSize: 12 B\nhello world\n\nFile: single-line.txt\nSize: 11 B\nSingle Line\n")
        .stderr("");
}

#[test]
fn header_padding_rule() {
    bat()
        .arg("--decorations=always")
        .arg("--style=header,rule")
        .arg("--terminal-width=80")
        .arg("test.txt")
        .arg("single-line.txt")
        .assert()
        .stdout(
            "File: test.txt
hello world
────────────────────────────────────────────────────────────────────────────────
File: single-line.txt
Single Line
",
        )
        .stderr("");
}

#[test]
fn header_full_padding_rule() {
    bat()
        .arg("--decorations=always")
        .arg("--style=header-filename,header-filesize,rule")
        .arg("--terminal-width=80")
        .arg("test.txt")
        .arg("single-line.txt")
        .assert()
        .stdout(
            "File: test.txt
Size: 12 B
hello world
────────────────────────────────────────────────────────────────────────────────
File: single-line.txt
Size: 11 B
Single Line
",
        )
        .stderr("");
}

#[test]
fn grid_overrides_rule() {
    bat()
        .arg("--decorations=always")
        .arg("--style=grid,rule")
        .arg("--terminal-width=80")
        .arg("test.txt")
        .arg("single-line.txt")
        .assert()
        .stdout(
            "\
────────────────────────────────────────────────────────────────────────────────
hello world
────────────────────────────────────────────────────────────────────────────────
────────────────────────────────────────────────────────────────────────────────
Single Line
────────────────────────────────────────────────────────────────────────────────
",
        )
        .stderr(
            "[bat warning]: Style 'rule' is a subset of style 'grid', 'rule' will not be visible.\n",
        );
}

#[cfg(target_os = "linux")]
#[test]
fn file_with_invalid_utf8_filename() {
    use std::ffi::OsStr;
    use std::fs::File;
    use std::io::Write;
    use std::os::unix::ffi::OsStrExt;

    let tmp_dir = tempdir().expect("can create temporary directory");
    let file_path = tmp_dir
        .path()
        .join(OsStr::from_bytes(b"test-invalid-utf8-\xC3(.rs"));
    {
        let mut file = File::create(&file_path).expect("can create temporary file");
        writeln!(file, "dummy content").expect("can write to file");
    }

    bat()
        .arg(file_path.as_os_str())
        .assert()
        .success()
        .stdout("dummy content\n");
}

#[test]
fn do_not_panic_regression_tests() {
    for filename in &[
        "issue_28.md",
        "issue_190.md",
        "issue_314.hs",
        "issue_914.rb",
        "issue_915.vue",
    ] {
        bat()
            .arg("--color=always")
            .arg(format!("regression_tests/{filename}"))
            .assert()
            .success();
    }
}

#[test]
fn do_not_detect_different_syntax_for_stdin_and_files() {
    let file = "regression_tests/issue_985.js";

    let cmd_for_file = bat()
        .arg("--color=always")
        .arg("--map-syntax=*.js:Markdown")
        .arg(format!("--file-name={file}"))
        .arg("--style=plain")
        .arg(file)
        .assert()
        .success();

    let cmd_for_stdin = bat()
        .arg("--color=always")
        .arg("--map-syntax=*.js:Markdown")
        .arg("--style=plain")
        .arg(format!("--file-name={file}"))
        .pipe_stdin(Path::new(EXAMPLES_DIR).join(file))
        .unwrap()
        .assert()
        .success();

    assert_eq!(
        from_utf8(&cmd_for_file.get_output().stdout).expect("output is valid utf-8"),
        from_utf8(&cmd_for_stdin.get_output().stdout).expect("output is valid utf-8")
    );
}

#[test]
fn map_syntax_glob_may_contain_colons() {
    let highlight_stdin = |args: &[&str]| {
        bat()
            .args(["--color=always", "--style=plain", "--file-name=x1:y.js"])
            .args(args)
            .write_stdin("# heading\n")
            .assert()
            .success()
            .get_output()
            .stdout
            .clone()
    };

    assert_eq!(
        highlight_stdin(&["--map-syntax=x1:*.js:Markdown"]),
        highlight_stdin(&["--language=Markdown"]),
    );
}

#[test]
fn map_syntax_without_colon_is_rejected() {
    bat()
        .arg("--map-syntax=Markdown")
        .arg("test.txt")
        .assert()
        .failure()
        .stderr(predicate::str::contains("Invalid syntax mapping"));
}

#[cfg(windows)]
#[test]
fn map_syntax_glob_with_drive_letter() {
    let dir = tempdir().unwrap();
    let dir = dir.path().to_str().unwrap();
    assert_eq!(dir.as_bytes()[1], b':', "{dir}");
    let file = format!(r"{dir}\file.conf");
    std::fs::write(&file, "# heading\n").unwrap();

    let highlight_file = |args: &[&str]| {
        bat()
            .args(["--color=always", "--style=plain"])
            .args(args)
            .arg(&file)
            .assert()
            .success()
            .get_output()
            .stdout
            .clone()
    };

    let markdown = highlight_file(&["--language=Markdown"]);
    for glob in [
        format!(r"{dir}\*.conf"),
        format!(r"{dir}\*.conf").replace('\\', "/"),
    ] {
        assert_eq!(
            highlight_file(&[&format!("--map-syntax={glob}:Markdown")]),
            markdown,
            "{glob}"
        );
    }
}

#[cfg(windows)]
#[test]
fn builtin_mapping_below_home_on_windows() {
    let home = tempdir().unwrap();
    let dir = home.path().join(".config").join("git");
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join("config");
    std::fs::write(&file, "[user]\n\tname = bat\n").unwrap();

    let highlight_file = |args: &[&str]| {
        bat()
            .args(["--color=always", "--style=plain"])
            .env("HOME", home.path())
            .args(args)
            .arg(&file)
            .assert()
            .success()
            .get_output()
            .stdout
            .clone()
    };

    assert_eq!(
        highlight_file(&[]),
        highlight_file(&["--language=Git Config"])
    );
}

#[test]
fn no_first_line_fallback_when_mapping_to_invalid_syntax() {
    let file = "regression_tests/first_line_fallback.invalid-syntax";

    bat()
        .arg("--color=always")
        .arg("--map-syntax=*.invalid-syntax:InvalidSyntax")
        .arg(format!("--file-name={file}"))
        .arg("--style=plain")
        .arg(file)
        .assert()
        .failure()
        .stderr(predicate::str::contains("unknown syntax: 'InvalidSyntax'"));
}

#[test]
fn stdin_detects_bash_from_first_line() {
    let content = "#!/bin/bash\necho hi\n";

    let detected_output = bat()
        .arg("--color=always")
        .arg("--style=plain")
        .write_stdin(content)
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    let explicit_output = bat()
        .arg("--color=always")
        .arg("--style=plain")
        .arg("--language=bash")
        .write_stdin(content)
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    assert_eq!(
        from_utf8(&detected_output).expect("output is valid utf-8"),
        from_utf8(&explicit_output).expect("output is valid utf-8")
    );
}

#[test]
fn stdin_detects_diff_from_first_line() {
    let content = "diff --git a/x b/y\n--- a/x\n+++ b/y\n@@ -1 +1 @@\n-old\n+new\n";

    let detected_output = bat()
        .arg("--color=always")
        .arg("--style=plain")
        .write_stdin(content)
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    let explicit_output = bat()
        .arg("--color=always")
        .arg("--style=plain")
        .arg("--language=diff")
        .write_stdin(content)
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    assert_eq!(
        from_utf8(&detected_output).expect("output is valid utf-8"),
        from_utf8(&explicit_output).expect("output is valid utf-8")
    );
}

#[test]
fn empty_stdin_does_not_detect_syntax() {
    bat()
        .arg("--color=always")
        .arg("--style=plain")
        .write_stdin("")
        .assert()
        .success()
        .stdout("")
        .stderr("");
}

#[test]
fn binary_stdin_does_not_detect_syntax_from_invalid_utf8_first_line() {
    let content = b"#!/bin/bash\xff\necho hi\n";

    let detected_output = bat()
        .arg("--binary=as-text")
        .arg("--color=always")
        .arg("--style=plain")
        .write_stdin(content.as_slice())
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    let plain_text_output = bat()
        .arg("--binary=as-text")
        .arg("--color=always")
        .arg("--style=plain")
        .arg("--language=txt")
        .write_stdin(content.as_slice())
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    assert_eq!(
        from_utf8(&detected_output).expect("output is valid utf-8"),
        from_utf8(&plain_text_output).expect("output is valid utf-8")
    );
}

#[test]
fn explicit_language_overrides_stdin_first_line_detection() {
    let content = "diff --git a/x b/y\n--- a/x\n+++ b/y\n@@ -1 +1 @@\n-old\n+new\n";

    let detected_output = bat()
        .arg("--color=always")
        .arg("--style=plain")
        .write_stdin(content)
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    let explicit_output = bat()
        .arg("--color=always")
        .arg("--style=plain")
        .arg("--language=json")
        .arg("-")
        .write_stdin(content)
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    assert_ne!(
        from_utf8(&detected_output).expect("output is valid utf-8"),
        from_utf8(&explicit_output).expect("output is valid utf-8")
    );
}

#[test]
fn fallback_syntax_is_used_when_no_syntax_is_detected() {
    let content = "# comment\nfoo=bar\n";

    let fallback_output = bat()
        .arg("--color=always")
        .arg("--style=plain")
        .arg("--file-name=unknown.fallbacksyntax")
        .arg("--fallback-syntax=bash")
        .write_stdin(content)
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    let explicit_output = bat()
        .arg("--color=always")
        .arg("--style=plain")
        .arg("--language=bash")
        .arg("--file-name=unknown.fallbacksyntax")
        .write_stdin(content)
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    assert_eq!(
        from_utf8(&fallback_output).expect("output is valid utf-8"),
        from_utf8(&explicit_output).expect("output is valid utf-8")
    );
}

#[test]
fn fallback_syntax_does_not_override_detected_syntax() {
    let content = "fn main() { println!(\"hello\"); }\n";

    let with_fallback = bat()
        .arg("--color=always")
        .arg("--style=plain")
        .arg("--file-name=test.rs")
        .arg("--fallback-syntax=json")
        .write_stdin(content)
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    let without_fallback = bat()
        .arg("--color=always")
        .arg("--style=plain")
        .arg("--file-name=test.rs")
        .write_stdin(content)
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    assert_eq!(
        from_utf8(&with_fallback).expect("output is valid utf-8"),
        from_utf8(&without_fallback).expect("output is valid utf-8")
    );
}

#[test]
fn fallback_syntax_does_not_override_explicit_language() {
    let content = "{\"a\": 1}\n";

    let with_fallback = bat()
        .arg("--color=always")
        .arg("--style=plain")
        .arg("--language=json")
        .arg("--fallback-syntax=rust")
        .arg("--file-name=unknown.fallbacksyntax")
        .write_stdin(content)
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    let without_fallback = bat()
        .arg("--color=always")
        .arg("--style=plain")
        .arg("--language=json")
        .arg("--file-name=unknown.fallbacksyntax")
        .write_stdin(content)
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    assert_eq!(
        from_utf8(&with_fallback).expect("output is valid utf-8"),
        from_utf8(&without_fallback).expect("output is valid utf-8")
    );
}

#[test]
fn invalid_fallback_syntax_returns_error() {
    bat()
        .arg("--color=always")
        .arg("--style=plain")
        .arg("--file-name=unknown.fallbacksyntax")
        .arg("--fallback-syntax=InvalidSyntax")
        .write_stdin("foo\n")
        .assert()
        .failure()
        .stderr(predicate::str::contains("unknown syntax: 'InvalidSyntax'"));
}

#[test]
fn show_all_mode() {
    bat()
        .arg("--show-all")
        .arg("nonprintable.txt")
        .assert()
        .stdout("hello·world␊\n├──┤␍␀␇␈␛")
        .stderr("");
}

#[test]
fn show_all_extends_tab_markers_to_next_tabstop() {
    bat()
        .arg("tabs.txt")
        .arg("--show-all")
        .arg("--tabs=4")
        .arg("--style=plain")
        .assert()
        .success()
        .stdout(
            "├──┤1├─┤2├─┤3├─┤4␊
1├─┤?␊
22├┤?␊
333↹?␊
4444├──┤?␊
55555├─┤?␊
666666├┤?␊
7777777↹?␊
88888888├──┤?␊
",
        );
}

#[test]
fn show_all_extends_tab_markers_to_next_tabstop_width_8() {
    bat()
        .arg("tabs.txt")
        .arg("--show-all")
        .arg("--tabs=8")
        .arg("--style=plain")
        .assert()
        .success()
        .stdout(
            "├──────┤1├─────┤2├─────┤3├─────┤4␊
1├─────┤?␊
22├────┤?␊
333├───┤?␊
4444├──┤?␊
55555├─┤?␊
666666├┤?␊
7777777↹?␊
88888888├──────┤?␊
",
        );
}

#[test]
fn show_all_with_caret_notation() {
    bat()
        .arg("--show-all")
        .arg("--nonprintable-notation=caret")
        .arg("nonprintable.txt")
        .assert()
        .stdout("hello·world^J\n├──┤^M^@^G^H^[")
        .stderr("");

    bat()
        .arg("--show-all")
        .arg("--nonprintable-notation=caret")
        .arg("control_characters.txt")
        .assert()
        .stdout("^@^A^B^C^D^E^F^G^H├─┤^J\n^K^L^M^N^O^P^Q^R^S^T^U^V^W^X^Y^Z^[^\\^]^^^_^?")
        .stderr("");
}

#[test]
fn show_all_with_unicode() {
    bat()
        .arg("--show-all")
        .arg("--nonprintable-notation=unicode")
        .arg("control_characters.txt")
        .assert()
        .stdout("␀␁␂␃␄␅␆␇␈├─┤␊\n␋␌␍␎␏␐␑␒␓␔␕␖␗␘␙␚␛␜␝␞␟␡")
        .stderr("");
}

#[test]
fn binary_as_text() {
    bat()
        .arg("--binary=as-text")
        .arg("control_characters.txt")
        .assert()
        .stdout("\x00\x01\x02\x03\x04\x05\x06\x07\x08\x09\x0A\x0B\x0C\x0D\x0E\x0F\x10\x11\x12\x13\x14\x15\x16\x17\x18\x19\x1A\x1B\x1C\x1D\x1E\x1F\x7F")
        .stderr("");
}

#[test]
fn binary_as_text_control_char_width() {
    // Control characters are displayed as caret notation (e.g. ^@) by the
    // terminal, occupying 2 columns each. With 20 NUL bytes (40 columns) +
    // "END" (3 columns) = 43 columns, wrapping at terminal width 40 must
    // produce 2 lines, not 1. See #3631.
    bat()
        .arg("--binary=as-text")
        .arg("--wrap=character")
        .arg("--terminal-width=40")
        .arg("--decorations=always")
        .arg("--style=plain")
        .arg("--color=never")
        .arg("regression_tests/issue_3631.txt")
        .assert()
        .success()
        .stdout(predicate::function(|s: &str| s.lines().count() == 2));
}

#[test]
fn no_strip_overstrike_for_plain_text() {
    // Overstrike is preserved for plain text files (no syntax highlighting)
    bat()
        .arg("--color=never")
        .arg("--decorations=never")
        .arg("overstrike.txt")
        .assert()
        .success()
        .stdout("B\x08Bold t\x08te\x08ex\x08xt\x08t and _\x08u_\x08n_\x08d_\x08e_\x08r_\x08l_\x08i_\x08n_\x08e\n")
        .stderr("");
}

#[test]
fn strip_overstrike_with_syntax_highlighting() {
    // Overstrike is stripped for certain syntax highlighting like command help.
    bat()
        .arg("--force-colorization")
        .arg("--language=help")
        .arg("overstrike.txt")
        .assert()
        .success()
        .stdout(predicate::str::contains("Bold text and underline"))
        .stderr("");
}

#[test]
fn strip_overstrike_for_manpage_syntax() {
    // Overstrike is stripped for .man files (Manpage syntax)
    bat()
        .arg("--force-colorization")
        .arg("git-commit.man")
        .assert()
        .success()
        .stdout(predicate::str::contains("NAME"))
        .stdout(predicate::str::contains("git-commit - Record changes"))
        .stdout(predicate::str::is_match(r"\x1b\[38;[0-9;]+m--interactive\x1b\[").unwrap())
        .stderr("");
}

#[test]
fn no_strip_overstrike_for_other_syntax() {
    // Overstrike is NOT stripped for other syntaxes (e.g., Rust)
    bat()
        .arg("--force-colorization")
        .arg("--language=rust")
        .arg("overstrike.txt")
        .assert()
        .success()
        .stdout(predicate::str::contains("\x08"))
        .stderr("");
}

#[test]
fn show_all_shows_backspace_with_caret_notation() {
    // --show-all should display backspace characters (not strip them)
    bat()
        .arg("--show-all")
        .arg("--nonprintable-notation=caret")
        .arg("--decorations=never")
        .arg("overstrike.txt")
        .assert()
        .success()
        .stdout(predicate::str::contains("^H"))
        .stderr("");
}

#[test]
fn no_paging_arg() {
    bat()
        .arg("--no-paging")
        .arg("--color=never")
        .arg("--decorations=never")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout("Single Line");
}

#[test]
fn no_paging_short_arg() {
    bat()
        .arg("-P")
        .arg("--color=never")
        .arg("--decorations=never")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout("Single Line");
}

#[test]
fn no_pager_arg() {
    bat()
        .arg("--no-pager")
        .arg("--color=never")
        .arg("--decorations=never")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout("Single Line");
}

#[test]
fn plain_mode_does_not_add_nonexisting_newline() {
    bat()
        .arg("--paging=never")
        .arg("--color=never")
        .arg("--decorations=always")
        .arg("--style=plain")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout("Single Line");
}

// Regression test for https://github.com/sharkdp/bat/issues/299
#[test]
#[cfg(feature = "git")] // Expected output assumes git is enabled
fn grid_for_file_without_newline() {
    bat()
        .arg("--paging=never")
        .arg("--color=never")
        .arg("--terminal-width=80")
        .arg("--wrap=never")
        .arg("--decorations=always")
        .arg("--style=full")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout(
            "\
─────┬──────────────────────────────────────────────────────────────────────────
     │ File: single-line.txt
     │ Size: 11 B
─────┼──────────────────────────────────────────────────────────────────────────
   1 │ Single Line
─────┴──────────────────────────────────────────────────────────────────────────
",
        )
        .stderr("");
}

// For ANSI theme, use underscore as a highlighter
#[test]
fn ansi_highlight_underline() {
    bat()
        .arg("--paging=never")
        .arg("--color=always")
        .arg("--terminal-width=80")
        .arg("--wrap=never")
        .arg("--decorations=always")
        .arg("--theme=ansi")
        .arg("--style=plain")
        .arg("--highlight-line=1")
        .write_stdin("Ansi Underscore Test\nAnother Line")
        .assert()
        .success()
        .stdout("\x1B[4mAnsi Underscore Test\n\x1B[24mAnother Line")
        .stderr("");
}

// Highlighting lines must not emit escape sequences when colors are disabled
#[test]
fn highlight_line_without_colors() {
    for wrap in ["--wrap=never", "--wrap=character"] {
        for theme in ["--theme=Coldark-Dark", "--theme=ansi"] {
            for color in ["--color=never", "--color=auto"] {
                bat()
                    .arg("--paging=never")
                    .arg(color)
                    .arg("--terminal-width=80")
                    .arg(wrap)
                    .arg(theme)
                    .arg("--decorations=always")
                    .arg("--style=numbers")
                    .arg("--highlight-line=1")
                    .write_stdin("First Line\nSecond Line\n")
                    .assert()
                    .success()
                    .stdout("   1 First Line\n   2 Second Line\n")
                    .stderr("");
            }
        }
    }
}

#[cfg(unix)]
#[test]
fn highlight_line_respects_no_color_on_terminal() {
    for wrap in ["--wrap=never", "--wrap=character"] {
        for theme in ["--theme=Coldark-Dark", "--theme=ansi"] {
            for no_color in ["", "1"] {
                let OpenptyResult { master, slave } = openpty(None, None).unwrap();
                let mut master = File::from(master);
                // Keep a slave open until the output is read: macOS discards unread PTY
                // output when the last slave closes.
                let slave = File::from(slave);
                let mut child = bat_raw_command()
                    .args([
                        "--paging=never",
                        "--color=auto",
                        "--terminal-width=80",
                        "--decorations=always",
                        "--style=numbers",
                        "--highlight-line=1",
                        wrap,
                        theme,
                        "test.txt",
                    ])
                    .env("TERM", "xterm-256color")
                    .env("NO_COLOR", no_color)
                    .stdin(Stdio::null())
                    .stdout(slave.try_clone().unwrap())
                    .stderr(Stdio::piped())
                    .spawn()
                    .unwrap();

                // This fixture fits in the PTY buffer, so the child can exit before reading it.
                if child.wait_timeout(CHILD_WAIT_TIMEOUT).unwrap().is_none() {
                    child.kill().unwrap();
                    child.wait().unwrap();
                    panic!("bat did not exit");
                }
                let output = child.wait_with_output().unwrap();
                assert!(output.status.success());
                assert!(output.stderr.is_empty());

                let stdout = read_pty_output(&mut master);
                if no_color.is_empty() {
                    // Prove the PTY enables automatic color detection without NO_COLOR.
                    assert!(stdout.contains(&b'\x1b'), "{wrap} {theme}: {stdout:?}");
                } else {
                    assert_eq!(stdout, b"   1 hello world\r\n", "{wrap} {theme}");
                }
            }
        }
    }
}

// we don't really test other color schemes in the syntax-tests/source vs highlighted stuff
// so here a simple integration test has been made for the ANSI theme,
// which lives directly inside the bat repository
#[test]
fn ansi_highlight_json_keys() {
    bat()
        .arg("--paging=never")
        .arg("--color=always")
        .arg("--decorations=never")
        .arg("--theme=ansi")
        .arg("--language=json")
        .write_stdin("{\"foo\": \"bar\", \"test\": [123, \"baz\"] }")
        .assert()
        .success()
        .stdout("{\x1B[34m\"\x1B[0m\x1B[34mfoo\x1B[0m\x1B[34m\"\x1B[0m: \x1B[32m\"\x1B[0m\x1B[32mbar\x1B[0m\x1B[32m\"\x1B[0m, \x1B[34m\"\x1B[0m\x1B[34mtest\x1B[0m\x1B[34m\"\x1B[0m: [\x1B[33m123\x1B[0m, \x1B[32m\"\x1B[0m\x1B[32mbaz\x1B[0m\x1B[32m\"\x1B[0m] }")
        .stderr("");
}

// Ensure that ANSI passthrough is emitted properly for both wrapping and non-wrapping printer.
// See https://github.com/sharkdp/bat/issues/2307 for what common use case this test tests.
#[test]
fn ansi_passthrough_emit() {
    for wrapping in &["never", "character"] {
        bat()
            .arg("--paging=never")
            .arg("--color=never")
            .arg("--terminal-width=80")
            .arg(format!("--wrap={wrapping}"))
            .arg("--decorations=always")
            .arg("--style=plain")
            .write_stdin("\x1B[33mColor\nColor \x1B[m\nPlain\n")
            .assert()
            .success()
            .stdout("\x1B[33m\x1B[33mColor\n\x1B[33mColor \x1B[m\nPlain\n")
            .stderr("");
    }
}

// Ensure that a colon-form SGR sequence (curly underline) does not reset the
// tracked attributes when the line is wrapped: the continuation line must
// re-emit the bold red underline, not lose it.
#[test]
fn ansi_sgr_colon_form_survives_wrapping() {
    bat()
        .arg("--paging=never")
        .arg("--color=never")
        .arg("--terminal-width=20")
        .arg("--wrap=character")
        .arg("--decorations=always")
        .arg("--style=plain")
        .write_stdin("\x1B[1;31m\x1B[4:3mBold red underline....wrap here.\n")
        .assert()
        .success()
        .stdout(
            "\x1B[1;31m\x1B[4:3m\x1B[31m\x1B[1m\x1B[4mBold red underline..\n\
             \x1B[31m\x1B[1m\x1B[4m..wrap here.\n",
        )
        .stderr("");
}

// Ensure that a simple ANSI sequence passthrough is emitted properly on wrapped lines.
// This also helps ensure that escape sequences are counted as part of the visible characters when wrapping.
#[test]
fn ansi_sgr_emitted_when_wrapped() {
    bat()
        .arg("--paging=never")
        .arg("--color=never")
        .arg("--terminal-width=20")
        .arg("--wrap=character")
        .arg("--decorations=always")
        .arg("--style=plain")
        .write_stdin("\x1B[33mColor...............Also color.\n")
        .assert()
        .success()
        .stdout("\x1B[33m\x1B[33mColor...............\n\x1B[33mAlso color.\n")
        // FIXME:              ~~~~~~~~ should not be emitted twice.
        .stderr("");
}

// Ensure that a simple ANSI sequence passthrough is emitted properly on wrapped lines.
// This also helps ensure that escape sequences are counted as part of the visible characters when wrapping.
#[test]
fn ansi_hyperlink_emitted_when_wrapped() {
    bat()
        .arg("--paging=never")
        .arg("--color=never")
        .arg("--terminal-width=20")
        .arg("--wrap=character")
        .arg("--decorations=always")
        .arg("--style=plain")
        .write_stdin("\x1B]8;;http://example.com/\x1B\\Hyperlinks..........Wrap across lines.\n")
        .assert()
        .success()
        .stdout("\x1B]8;;http://example.com/\x1B\\\x1B]8;;http://example.com/\x1B\\Hyperlinks..........\x1B]8;;\x1B\\\n\x1B]8;;http://example.com/\x1B\\Wrap across lines.\n")
        // FIXME:                                      ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ should not be emitted twice.
        .stderr("");
}

// Ensure that multiple ANSI sequence SGR attributes are combined when emitted on wrapped lines.
#[test]
fn ansi_sgr_joins_attributes_when_wrapped() {
    bat()
            .arg("--paging=never")
            .arg("--color=never")
            .arg("--terminal-width=20")
            .arg("--wrap=character")
            .arg("--decorations=always")
            .arg("--style=plain")
            .write_stdin("\x1B[33mColor. \x1B[1mBold.........Also bold and color.\n")
            .assert()
            .success()
            .stdout("\x1B[33m\x1B[33mColor. \x1B[1m\x1B[33m\x1B[1mBold.........\n\x1B[33m\x1B[1mAlso bold and color.\n")
            // FIXME:              ~~~~~~~~       ~~~~~~~~~~~~~~~ should not be emitted twice.
            .stderr("");
}

// Ensure that strikethrough (SGR 9) is tracked like the other attributes, so it is
// re-emitted (and therefore preserved) across a wrap boundary instead of being dropped.
#[test]
fn ansi_sgr_strike_joins_attributes_when_wrapped() {
    bat()
            .arg("--paging=never")
            .arg("--color=never")
            .arg("--terminal-width=20")
            .arg("--wrap=character")
            .arg("--decorations=always")
            .arg("--style=plain")
            .write_stdin("\x1B[33mColor. \x1B[9mStrike.......Struck+color.\n")
            .assert()
            .success()
            .stdout("\x1B[33m\x1B[33mColor. \x1B[9m\x1B[33m\x1B[9mStrike.......\n\x1B[33m\x1B[9mStruck+color.\n")
            // FIXME:              ~~~~~~~~       ~~~~~~~~~~~~~~~ should not be emitted twice.
            .stderr("");
}

// Ensure that reverse video (SGR 7) is tracked like the other attributes, so it is
// re-emitted (and therefore preserved) across a wrap boundary instead of being dropped.
#[test]
fn ansi_sgr_reverse_joins_attributes_when_wrapped() {
    bat()
            .arg("--paging=never")
            .arg("--color=never")
            .arg("--terminal-width=20")
            .arg("--wrap=character")
            .arg("--decorations=always")
            .arg("--style=plain")
            .write_stdin("\x1B[33mColor. \x1B[7mReverse......Reversed+color.\n")
            .assert()
            .success()
            .stdout("\x1B[33m\x1B[33mColor. \x1B[7m\x1B[33m\x1B[7mReverse......\n\x1B[33m\x1B[7mReversed+color.\n")
            // FIXME:              ~~~~~~~~       ~~~~~~~~~~~~~~~ should not be emitted twice.
            .stderr("");
}

// Ensure that blink (SGR 5) is tracked like the other attributes, so it is
// re-emitted (and therefore preserved) across a wrap boundary instead of being dropped.
#[test]
fn ansi_sgr_blink_joins_attributes_when_wrapped() {
    bat()
            .arg("--paging=never")
            .arg("--color=never")
            .arg("--terminal-width=20")
            .arg("--wrap=character")
            .arg("--decorations=always")
            .arg("--style=plain")
            .write_stdin("\x1B[33mColor. \x1B[5mBlink.......Blinked+color.\n")
            .assert()
            .success()
            .stdout("\x1B[33m\x1B[33mColor. \x1B[5m\x1B[33m\x1B[5mBlink.......B\n\x1B[33m\x1B[5mlinked+color.\n")
            // FIXME:              ~~~~~~~~       ~~~~~~~~~~~~~~~ should not be emitted twice.
            .stderr("");
}

// Ensure that conceal (SGR 8) is tracked like the other attributes, so it is
// re-emitted (and therefore preserved) across a wrap boundary instead of being dropped.
#[test]
fn ansi_sgr_conceal_joins_attributes_when_wrapped() {
    bat()
            .arg("--paging=never")
            .arg("--color=never")
            .arg("--terminal-width=20")
            .arg("--wrap=character")
            .arg("--decorations=always")
            .arg("--style=plain")
            .write_stdin("\x1B[33mColor. \x1B[8mConceal......Concealed+color.\n")
            .assert()
            .success()
            .stdout("\x1B[33m\x1B[33mColor. \x1B[8m\x1B[33m\x1B[8mConceal......\n\x1B[33m\x1B[8mConcealed+color.\n")
            // FIXME:              ~~~~~~~~       ~~~~~~~~~~~~~~~ should not be emitted twice.
            .stderr("");
}

// Ensure that overline (SGR 53) is tracked like the other attributes, so it is
// re-emitted (and therefore preserved) across a wrap boundary instead of being dropped.
#[test]
fn ansi_sgr_overline_joins_attributes_when_wrapped() {
    bat()
            .arg("--paging=never")
            .arg("--color=never")
            .arg("--terminal-width=20")
            .arg("--wrap=character")
            .arg("--decorations=always")
            .arg("--style=plain")
            .write_stdin("\x1B[33mColor. \x1B[53mOverline.....Overlined+color.\n")
            .assert()
            .success()
            .stdout("\x1B[33m\x1B[33mColor. \x1B[53m\x1B[33m\x1B[53mOverline.....\n\x1B[33m\x1B[53mOverlined+color.\n")
            // FIXME:              ~~~~~~~~       ~~~~~~~~~~~~~~~ should not be emitted twice.
            .stderr("");
}

#[test]
fn ignored_suffix_arg() {
    bat()
        .arg("-f")
        .arg("--theme")
        .arg("Monokai Extended")
        .arg("-p")
        .arg("test.json~")
        .assert()
        .success()
        .stdout("\u{1b}[38;5;231m{\u{1b}[0m\u{1b}[38;5;208m\"\u{1b}[0m\u{1b}[38;5;208mtest\u{1b}[0m\u{1b}[38;5;208m\"\u{1b}[0m\u{1b}[38;5;231m:\u{1b}[0m\u{1b}[38;5;231m \u{1b}[0m\u{1b}[38;5;186m\"\u{1b}[0m\u{1b}[38;5;186mvalue\u{1b}[0m\u{1b}[38;5;186m\"\u{1b}[0m\u{1b}[38;5;231m}\u{1b}[0m")
        .stderr("");

    bat()
        .arg("-f")
        .arg("--theme")
        .arg("Monokai Extended")
        .arg("-p")
        .arg("--ignored-suffix=.suffix")
        .arg("test.json.suffix")
        .assert()
        .success()
        .stdout("\u{1b}[38;5;231m{\u{1b}[0m\u{1b}[38;5;208m\"\u{1b}[0m\u{1b}[38;5;208mtest\u{1b}[0m\u{1b}[38;5;208m\"\u{1b}[0m\u{1b}[38;5;231m:\u{1b}[0m\u{1b}[38;5;231m \u{1b}[0m\u{1b}[38;5;186m\"\u{1b}[0m\u{1b}[38;5;186mvalue\u{1b}[0m\u{1b}[38;5;186m\"\u{1b}[0m\u{1b}[38;5;231m}\u{1b}[0m")
        .stderr("");

    bat()
        .arg("-f")
        .arg("--theme")
        .arg("Monokai Extended")
        .arg("-p")
        .arg("test.json.suffix")
        .assert()
        .success()
        .stdout("\u{1b}[38;5;231m{\"test\": \"value\"}\u{1b}[0m")
        .stderr("");
}

#[test]
fn ignored_suffix_arg_empty() {
    bat()
        .arg("-f")
        .arg("--theme")
        .arg("ansi")
        .arg("-p")
        .arg("--ignored-suffix=")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n")
        .stderr("");
}

fn wrapping_test(wrap_flag: &str, expect_wrap: bool) {
    let expected = match expect_wrap {
        true =>
            "abcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyzabcde\nfghigklmnopqrstuvxyz\n",
        false =>
            "abcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyz\n",
    };

    bat()
        .arg(wrap_flag)
        .arg("--style=rule")
        .arg("--color=never")
        .arg("--decorations=always")
        .arg("--terminal-width=80")
        .arg("long-single-line.txt")
        .assert()
        .success()
        .stdout(expected.to_owned())
        .stderr("");
}

#[test]
fn no_line_wrapping_when_set_to_never() {
    wrapping_test("--wrap=never", false);
}

#[test]
fn line_wrapping_when_auto() {
    wrapping_test("--wrap=auto", true);
}

#[test]
fn no_line_wrapping_with_s_flag() {
    wrapping_test("-S", false);
}

#[test]
fn no_wrapping_with_chop_long_lines() {
    wrapping_test("--chop-long-lines", false);
}

#[test]
#[serial]
fn wrap_never_flag_respected_with_paging_always() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .arg("--pager=cat")
            .arg("--paging=always")
            .arg("--wrap=never")
            .arg("--color=never")
            .arg("--decorations=never")
            .arg("--style=plain")
            .write_stdin("abcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyz\n")
            .assert()
            .success()
            .stdout(predicate::str::contains("abcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyz").normalize())
            .stderr("");
    });
}

#[test]
#[serial]
fn s_flag_respected_with_paging_always() {
    mocked_pagers::with_mocked_versions_of_more_and_most_in_path(|| {
        bat()
            .arg("--pager=cat")
            .arg("--paging=always")
            .arg("-S")
            .arg("--color=never")
            .arg("--decorations=never")
            .arg("--style=plain")
            .write_stdin("abcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyz\n")
            .assert()
            .success()
            .stdout(predicate::str::contains("abcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyzabcdefghigklmnopqrstuvxyz").normalize())
            .stderr("");
    });
}

#[test]
fn theme_arg_overrides_env() {
    bat()
        .env("BAT_THEME", "TwoDark")
        .arg("--paging=never")
        .arg("--color=always")
        .arg("--terminal-width=80")
        .arg("--wrap=never")
        .arg("--decorations=always")
        .arg("--theme=ansi")
        .arg("--style=plain")
        .arg("--highlight-line=1")
        .write_stdin("Ansi Underscore Test\nAnother Line")
        .assert()
        .success()
        .stdout("\x1B[4mAnsi Underscore Test\n\x1B[24mAnother Line")
        .stderr("");
}

#[test]
fn theme_arg_overrides_env_withconfig() {
    bat_with_config()
        .env("BAT_CONFIG_PATH", "bat-theme.conf")
        .env("BAT_THEME", "TwoDark")
        .arg("--paging=never")
        .arg("--color=always")
        .arg("--terminal-width=80")
        .arg("--wrap=never")
        .arg("--decorations=always")
        .arg("--theme=ansi")
        .arg("--style=plain")
        .arg("--highlight-line=1")
        .write_stdin("Ansi Underscore Test\nAnother Line")
        .assert()
        .success()
        .stdout("\x1B[4mAnsi Underscore Test\n\x1B[24mAnother Line")
        .stderr("");
}

#[test]
fn theme_light_env_var_is_respected() {
    bat()
        .env("BAT_THEME_LIGHT", "Coldark-Cold")
        .env("COLORTERM", "truecolor")
        .arg("--theme=light")
        .arg("--paging=never")
        .arg("--color=always")
        .arg("--terminal-width=80")
        .arg("--wrap=never")
        .arg("--decorations=always")
        .arg("--style=plain")
        .arg("--highlight-line=1")
        .write_stdin("Lorem Ipsum")
        .assert()
        .success()
        .stdout("\x1B[48;2;208;218;231;38;2;17;27;39mLorem Ipsum\x1B[0m")
        .stderr("");
}

#[test]
fn theme_dark_env_var_is_respected() {
    bat()
        .env("BAT_THEME_DARK", "Coldark-Dark")
        .env("COLORTERM", "truecolor")
        .arg("--theme=dark")
        .arg("--paging=never")
        .arg("--color=always")
        .arg("--terminal-width=80")
        .arg("--wrap=never")
        .arg("--decorations=always")
        .arg("--style=plain")
        .arg("--highlight-line=1")
        .write_stdin("Lorem Ipsum")
        .assert()
        .success()
        .stdout("\x1B[48;2;33;48;67;38;2;227;234;242mLorem Ipsum\x1B[0m")
        .stderr("");
}

#[test]
fn theme_env_overrides_config() {
    bat_with_config()
        .env("BAT_CONFIG_PATH", "bat-theme.conf")
        .env("BAT_THEME", "ansi")
        .arg("--paging=never")
        .arg("--color=always")
        .arg("--terminal-width=80")
        .arg("--wrap=never")
        .arg("--decorations=always")
        .arg("--style=plain")
        .arg("--highlight-line=1")
        .write_stdin("Ansi Underscore Test\nAnother Line")
        .assert()
        .success()
        .stdout("\x1B[4mAnsi Underscore Test\n\x1B[24mAnother Line")
        .stderr("");
}

#[test]
fn highlighting_is_skipped_on_long_lines() {
    let expected = "\u{1b}[38;5;231m{\u{1b}[0m\u{1b}[38;5;208m\"\u{1b}[0m\u{1b}[38;5;208mapi\u{1b}[0m\u{1b}[38;5;208m\"\u{1b}[0m\u{1b}[38;5;231m:\u{1b}[0m\n".to_owned() +
        "\u{1b}" +
        r#"[38;5;231m    {"ANGLE_instanced_arrays":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/ANGLE_instanced_arrays","spec_url":"https://www.khronos.org/registry/webgl/extensions/ANGLE_instanced_arrays/","support":{"chrome":{"version_added":"32"},"chrome_android":{"version_added":"32"},"edge":{"version_added":"12"},"firefox":{"version_added":"47"},"firefox_android":{"version_added":true},"ie":{"version_added":"11"},"opera":{"version_added":"19"},"opera_android":{"version_added":"19"},"safari":{"version_added":"8"},"safari_ios":{"version_added":"8"},"samsunginternet_android":{"version_added":"2.0"},"webview_android":{"version_added":"4.4"}},"status":{"experimental":false,"standard_track":true,"deprecated":false}},"drawArraysInstancedANGLE":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/ANGLE_instanced_arrays/drawArraysInstancedANGLE","spec_url":"https://www.khronos.org/registry/webgl/extensions/ANGLE_instanced_arrays/","support":{"chrome":{"version_added":"32"},"chrome_android":{"version_added":"32"},"edge":{"version_added":"12"},"firefox":{"version_added":"47"},"firefox_android":{"version_added":true},"ie":{"version_added":"11"},"opera":{"version_added":"19"},"opera_android":{"version_added":"19"},"safari":{"version_added":"8"},"safari_ios":{"version_added":"8"},"samsunginternet_android":{"version_added":"2.0"},"webview_android":{"version_added":"4.4"}},"status":{"experimental":false,"standard_track":true,"deprecated":false}}},"drawElementsInstancedANGLE":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/ANGLE_instanced_arrays/drawElementsInstancedANGLE","spec_url":"https://www.khronos.org/registry/webgl/extensions/ANGLE_instanced_arrays/","support":{"chrome":{"version_added":"32"},"chrome_android":{"version_added":"32"},"edge":{"version_added":"12"},"firefox":{"version_added":"47"},"firefox_android":{"version_added":true},"ie":{"version_added":"11"},"opera":{"version_added":"19"},"opera_android":{"version_added":"19"},"safari":{"version_added":"8"},"safari_ios":{"version_added":"8"},"samsunginternet_android":{"version_added":"2.0"},"webview_android":{"version_added":"4.4"}},"status":{"experimental":false,"standard_track":true,"deprecated":false}}},"vertexAttribDivisorANGLE":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/ANGLE_instanced_arrays/vertexAttribDivisorANGLE","spec_url":"https://www.khronos.org/registry/webgl/extensions/ANGLE_instanced_arrays/","support":{"chrome":{"version_added":"32"},"chrome_android":{"version_added":"32"},"edge":{"version_added":"12"},"firefox":{"version_added":"47"},"firefox_android":{"version_added":true},"ie":{"version_added":"11"},"opera":{"version_added":"19"},"opera_android":{"version_added":"19"},"safari":{"version_added":"8"},"safari_ios":{"version_added":"8"},"samsunginternet_android":{"version_added":"2.0"},"webview_android":{"version_added":"4.4"}},"status":{"experimental":false,"standard_track":true,"deprecated":false}}}},"AbortController":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/AbortController","spec_url":"https://dom.spec.whatwg.org/#interface-abortcontroller","support":{"chrome":{"version_added":"66"},"chrome_android":{"version_added":"66"},"edge":{"version_added":"16"},"firefox":{"version_added":"57"},"firefox_android":{"version_added":"57"},"ie":{"version_added":false},"nodejs":{"version_added":"15.0.0"},"opera":{"version_added":"53"},"opera_android":{"version_added":"47"},"safari":[{"version_added":"12.1"},{"version_added":"11.1","partial_implementation":true,"notes":"Even though <code>window.AbortController</code> is defined, it doesn't really abort <code>fetch</code> requests. See <a href='https://webkit.org/b/174980'>bug 174980</a>."}],"safari_ios":[{"version_added":"12.2"},{"version_added":"11.3","partial_implementation":true,"notes":"Even though <code>window.AbortController</code> is defined, it doesn't really abort <code>fetch</code> requests. See <a href='https://webkit.org/b/174980'>bug 174980</a>."}],"samsunginternet_android":{"version_added":"9.0"},"webview_android":{"version_added":"66"}},"status":{"experimental":true,"standard_track":true,"deprecated":false}},"AbortController":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/AbortController/AbortController","spec_url":"https://dom.spec.whatwg.org/#ref-for-dom-abortcontroller-abortcontroller①","description":"<code>AbortController()</code> constructor","support":{"chrome":{"version_added":"66"},"chrome_android":{"version_added":"66"},"edge":{"version_added":"16"},"firefox":{"version_added":"57"},"firefox_android":{"version_added":"57"},"ie":{"version_added":false},"nodejs":{"version_added":"15.0.0"},"opera":{"version_added":"53"},"opera_android":{"version_added":"47"},"safari":[{"version_added":"12.1"},{"version_added":"11.1","partial_implementation":true,"notes":"Even though <code>window.AbortController</code> is defined, it doesn't really abort <code>fetch</code> requests. See <a href='https://webkit.org/b/174980'>bug 174980</a>."}],"safari_ios":[{"version_added":"12.2"},{"version_added":"11.3","partial_implementation":true,"notes":"Even though <code>window.AbortController</code> is defined, it doesn't really abort <code>fetch</code> requests. See <a href='https://webkit.org/b/174980'>bug 174980</a>."}],"samsunginternet_android":{"version_added":"9.0"},"webview_android":{"version_added":"66"}},"status":{"experimental":true,"standard_track":true,"deprecated":false}}},"abort":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/AbortController/abort","spec_url":"https://dom.spec.whatwg.org/#ref-for-dom-abortcontroller-abortcontroller①","support":{"chrome":{"version_added":"66"},"chrome_android":{"version_added":"66"},"edge":{"version_added":"16"},"firefox":{"version_added":"57"},"firefox_android":{"version_added":"57"},"ie":{"version_added":false},"nodejs":{"version_added":"15.0.0"},"opera":{"version_added":"53"},"opera_android":{"version_added":"47"},"safari":[{"version_added":"12.1"},{"version_added":"11.1","partial_implementation":true,"notes":"Even though <code>window.AbortController</code> is defined, it doesn't really abort <code>fetch</code> requests. See <a href='https://webkit.org/b/174980'>bug 174980</a>."}],"safari_ios":[{"version_added":"12.2"},{"version_added":"11.3","partial_implementation":true,"notes":"Even though <code>window.AbortController</code> is defined, it doesn't really abort <code>fetch</code> requests. See <a href='https://webkit.org/b/174980'>bug 174980</a>."}],"samsunginternet_android":{"version_added":"9.0"},"webview_android":{"version_added":"66"}},"status":{"experimental":true,"standard_track":true,"deprecated":false}}},"signal":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/AbortController/signal","spec_url":"https://dom.spec.whatwg.org/#ref-for-dom-abortcontroller-signal②","support":{"chrome":{"version_added":"66"},"chrome_android":{"version_added":"66"},"edge":{"version_added":"16"},"firefox":{"version_added":"57"},"firefox_android":{"version_added":"57"},"ie":{"version_added":false},"nodejs":{"version_added":"15.0.0"},"opera":{"version_added":"53"},"opera_android":{"version_added":"47"},"safari":[{"version_added":"12.1"},{"version_added":"11.1","partial_implementation":true,"notes":"Even though <code>window.AbortController</code> is defined, it doesn't really abort <code>fetch</code> requests. See <a href='https://webkit.org/b/174980'>bug 174980</a>."}],"safari_ios":[{"version_added":"12.2"},{"version_added":"11.3","partial_implementation":true,"notes":"Even though <code>window.AbortController</code> is defined, it doesn't really abort <code>fetch</code> requests. See <a href='https://webkit.org/b/174980'>bug 174980</a>."}],"samsunginternet_android":{"version_added":"9.0"},"webview_android":{"version_added":"66"}},"status":{"experimental":true,"standard_track":true,"deprecated":false}}}},"AbortPaymentEvent":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/AbortPaymentEvent","support":{"chrome":{"version_added":"70"},"chrome_android":{"version_added":"70"},"edge":{"version_added":"79"},"firefox":{"version_added":false},"firefox_android":{"version_added":false},"ie":{"version_added":false},"opera":{"version_added":"57"},"opera_android":{"version_added":"49"},"safari":{"version_added":false},"safari_ios":{"version_added":false},"samsunginternet_android":{"version_added":"10.0"},"webview_android":{"version_added":false}},"status":{"experimental":true,"standard_track":false,"deprecated":false}},"AbortPaymentEvent":{"__compat":{"description":"<code>AbortPaymentEvent()</code> constructor","mdn_url":"https://developer.mozilla.org/docs/Web/API/AbortPaymentEvent/AbortPaymentEvent","support":{"chrome":{"version_added":"70"},"chrome_android":{"version_added":"70"},"edge":{"version_added":"79"},"firefox":{"version_added":false},"firefox_android":{"version_added":false},"ie":{"version_added":false},"opera":{"version_added":"57"},"opera_android":{"version_added":"49"},"safari":{"version_added":false},"safari_ios":{"version_added":false},"samsunginternet_android":{"version_added":"10.0"},"webview_android":{"version_added":false}},"status":{"experimental":true,"standard_track":false,"deprecated":false}}},"respondWith":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/AbortPaymentEvent/respondWith","support":{"chrome":{"version_added":"70"},"chrome_android":{"version_added":"70"},"edge":{"version_added":"79"},"firefox":{"version_added":false},"firefox_android":{"version_added":false},"ie":{"version_added":false},"opera":{"version_added":"57"},"opera_android":{"version_added":"49"},"safari":{"version_added":false},"safari_ios":{"version_added":false},"samsunginternet_android":{"version_added":"10.0"},"webview_android":{"version_added":false}},"status":{"experimental":true,"standard_track":false,"deprecated":false}}}},"AbortSignal":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/AbortSignal","spec_url":"https://dom.spec.whatwg.org/#interface-AbortSignal","support":{"chrome":{"version_added":"66"},"chrome_android":{"version_added":"66"},"edge":{"version_added":"16"},"firefox":{"version_added":"57"},"firefox_android":{"version_added":"57"},"ie":{"version_added":false},"nodejs":{"version_added":"15.0.0"},"opera":{"version_added":"53"},"opera_android":{"version_added":"47"},"safari":{"version_added":"11.1"},"safari_ios":{"version_added":"11.3"},"samsunginternet_android":{"version_added":"9.0"},"webview_android":{"version_added":"66"}},"status":{"experimental":false,"standard_track":true,"deprecated":false}},"abort":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/AbortSignal/abort","spec_url":"https://dom.spec.whatwg.org/#ref-for-dom-abortsignal-abort①","support":{"chrome":{"version_added":false},"chrome_android":{"version_added":false},"edge":{"version_added":false},"firefox":{"version_added":"88"},"firefox_android":{"version_added":"88"},"ie":{"version_added":false},"nodejs":{"version_added":false},"opera":{"version_added":false},"opera_android":{"version_added":false},"safari":{"version_added":false},"safari_ios":{"version_added":false},"samsunginternet_android":{"version_added":false},"webview_android":{"version_added":false}},"status":{"experimental":false,"standard_track":true,"deprecated":false}}},"abort_event":{"__compat":{"description":"<code>abort</code> event","mdn_url":"https://developer.mozilla.org/docs/Web/API/AbortSignal/abort_event","spec_url":"https://dom.spec.whatwg.org/#eventdef-abortsignal-abort","support":{"chrome":{"version_added":"66"},"chrome_android":{"version_added":"66"},"edge":{"version_added":"16"},"firefox":{"version_added":"57"},"firefox_android":{"version_added":"57"},"ie":{"version_added":false},"nodejs":{"version_added":"15.0.0"},"opera":{"version_added":"53"},"opera_android":{"version_added":"47"},"safari":{"version_added":"11.1"},"safari_ios":{"version_added":"11.3"},"samsunginternet_android":{"version_added":"9.0"},"webview_android":{"version_added":"66"}},"status":{"experimental":false,"standard_track":true,"deprecated":false}}},"aborted":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/AbortSignal/aborted","spec_url":"https://dom.spec.whatwg.org/#ref-for-dom-abortsignal-aborted①","support":{"chrome":{"version_added":"66"},"chrome_android":{"version_added":"66"},"edge":{"version_added":"16"},"firefox":{"version_added":"57"},"firefox_android":{"version_added":"57"},"ie":{"version_added":false},"nodejs":{"version_added":"15.0.0"},"opera":{"version_added":"53"},"opera_android":{"version_added":"47"},"safari":{"version_added":"11.1"},"safari_ios":{"version_added":"11.3"},"samsunginternet_android":{"version_added":"9.0"},"webview_android":{"version_added":"66"}},"status":{"experimental":false,"standard_track":true,"deprecated":false}}},"onabort":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/AbortSignal/onabort","spec_url":"https://dom.spec.whatwg.org/#abortsignal-onabort","support":{"chrome":{"version_added":"66"},"chrome_android":{"version_added":"66"},"edge":{"version_added":"16"},"firefox":{"version_added":"57"},"firefox_android":{"version_added":"57"},"ie":{"version_added":false},"nodejs":{"version_added":"15.0.0"},"opera":{"version_added":"53"},"opera_android":{"version_added":"47"},"safari":{"version_added":"11.1"},"safari_ios":{"version_added":"11.3"},"samsunginternet_android":{"version_added":"9.0"},"webview_android":{"version_added":"66"}},"status":{"experimental":false,"standard_track":true,"deprecated":false}}}},"AbsoluteOrientationSensor":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/AbsoluteOrientationSensor","spec_url":"https://w3c.github.io/orientation-sensor/#absoluteorientationsensor-interface","support":{"chrome":{"version_added":"67"},"chrome_android":{"version_added":"67"},"edge":{"version_added":"79"},"firefox":{"version_added":false},"firefox_android":{"version_added":false},"ie":{"version_added":false},"opera":{"version_added":"54"},"opera_android":{"version_added":"48"},"safari":{"version_added":false},"safari_ios":{"version_added":false},"samsunginternet_android":{"version_added":"9.0"},"webview_android":{"version_added":"67"}},"status":{"experimental":false,"standard_track":true,"deprecated":false}},"AbsoluteOrientationSensor":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/AbsoluteOrientationSensor/AbsoluteOrientationSensor","spec_url":"https://w3c.github.io/orientation-sensor/#dom-absoluteorientationsensor-absoluteorientationsensor","description":"<code>AbsoluteOrientationSensor()</code> constructor","support":{"chrome":{"version_added":"67"},"chrome_android":{"version_added":"67"},"edge":{"version_added":"79"},"firefox":{"version_added":false},"firefox_android":{"version_added":false},"ie":{"version_added":false},"opera":{"version_added":"54"},"opera_android":{"version_added":"48"},"safari":{"version_added":false},"safari_ios":{"version_added":false},"samsunginternet_android":{"version_added":"9.0"},"webview_android":{"version_added":"67"}},"status":{"experimental":false,"standard_track":true,"deprecated":false}}}},"AbstractRange":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/AbstractRange","spec_url":"https://dom.spec.whatwg.org/#interface-abstractrange","support":{"chrome":{"version_added":"90"},"chrome_android":{"version_added":"90"},"edge":[{"version_added":"90"},{"version_added":"18","version_removed":"79"}],"firefox":{"version_added":"69"},"firefox_android":{"version_added":false},"ie":{"version_added":false},"opera":{"version_added":false},"opera_android":{"version_added":false},"safari":{"version_added":"14.1"},"safari_ios":{"version_added":"14.5"},"samsunginternet_android":{"version_added":false},"webview_android":{"version_added":"90"}},"status":{"experimental":false,"standard_track":true,"deprecated":false}},"collapsed":{"__compat":{"mdn_url":"https://developer.mozilla.org/docs/Web/API/AbstractRange/collapsed","spec_url":"https://dom.spec.whatwg.org/#ref-for-dom-range-collapsed①","support":{"chrome":{"version_added":"90"},"chrome_android":{"version_added":"90"},"edge":[{"version_added":"90"},{"version_added":"18","version_removed":"79"}],"firefox":{"version_added":"69"},"firefox_android":{"version_added":false},"ie":{"version_added":false},"opera":{"version_added":false},"opera_android":"# +
        "\u{1b}[0m\n\u{1b}[38;5;231m    \u{1b}[0m\u{1b}[38;5;231m{\u{1b}[0m\u{1b}[38;5;208m\"\u{1b}[0m\u{1b}[38;5;208mversion_added\u{1b}[0m\u{1b}[38;5;208m\"\u{1b}[0m\u{1b}[38;5;231m:\u{1b}[0m\u{1b}[38;5;141mfalse\u{1b}[0m\u{1b}[38;5;231m}\u{1b}[0m\n";

    bat()
        .arg("-f")
        .arg("--theme")
        .arg("Monokai Extended")
        .arg("-p")
        .arg("longline.json")
        .assert()
        .success()
        .stdout(expected)
        .stderr("");
}

#[test]
fn all_global_git_config_locations_syntax_mapping_work() {
    let fake_home = Path::new(EXAMPLES_DIR).join("git").canonicalize().unwrap();
    let expected = "\u{1b}[38;5;231m[\u{1b}[0m\u{1b}[38;5;149muser\u{1b}[0m\u{1b}[38;5;231m]\u{1b}[0m
\u{1b}[38;5;231m    \u{1b}[0m\u{1b}[38;5;231memail\u{1b}[0m\u{1b}[38;5;231m \u{1b}[0m\u{1b}[38;5;203m=\u{1b}[0m\u{1b}[38;5;231m \u{1b}[0m\u{1b}[38;5;186mfoo@bar.net\u{1b}[0m
\u{1b}[38;5;231m    \u{1b}[0m\u{1b}[38;5;231mname\u{1b}[0m\u{1b}[38;5;231m \u{1b}[0m\u{1b}[38;5;203m=\u{1b}[0m\u{1b}[38;5;231m \u{1b}[0m\u{1b}[38;5;186mfoobar\u{1b}[0m
";

    bat()
        .env("XDG_CONFIG_HOME", fake_home.join(".config").as_os_str())
        .arg("-f")
        .arg("--theme")
        .arg("Monokai Extended")
        .arg("-p")
        .arg("git/.config/git/config")
        .assert()
        .success()
        .stdout(expected)
        .stderr("");

    bat()
        .env("HOME", fake_home.as_os_str())
        .arg("-f")
        .arg("--theme")
        .arg("Monokai Extended")
        .arg("-p")
        .arg("git/.config/git/config")
        .assert()
        .success()
        .stdout(expected)
        .stderr("");

    bat()
        .env("HOME", fake_home.as_os_str())
        .arg("-f")
        .arg("--theme")
        .arg("Monokai Extended")
        .arg("-p")
        .arg("git/.gitconfig")
        .assert()
        .success()
        .stdout(expected)
        .stderr("");
}

#[test]
fn map_syntax_and_ignored_suffix_work_together() {
    bat()
        .arg("-f")
        .arg("--theme")
        .arg("Monokai Extended")
        .arg("-p")
        .arg("--ignored-suffix=.suffix")
        .arg("--map-syntax=*.demo:JSON")
        .arg("test.demo.suffix")
        .assert()
        .success()
        .stdout("\u{1b}[38;5;231m{\u{1b}[0m\u{1b}[38;5;208m\"\u{1b}[0m\u{1b}[38;5;208mtest\u{1b}[0m\u{1b}[38;5;208m\"\u{1b}[0m\u{1b}[38;5;231m:\u{1b}[0m\u{1b}[38;5;231m \u{1b}[0m\u{1b}[38;5;186m\"\u{1b}[0m\u{1b}[38;5;186mvalue\u{1b}[0m\u{1b}[38;5;186m\"\u{1b}[0m\u{1b}[38;5;231m}\u{1b}[0m")
        .stderr("");

    bat()
        .arg("-f")
        .arg("--theme")
        .arg("Monokai Extended")
        .arg("-p")
        .arg("--ignored-suffix=.suffix")
        .arg("--ignored-suffix=.foo")
        .arg("--map-syntax=*.demo:JSON")
        .arg("test.demo.foo.suffix")
        .assert()
        .success()
        .stdout("\u{1b}[38;5;231m{\u{1b}[0m\u{1b}[38;5;208m\"\u{1b}[0m\u{1b}[38;5;208mtest\u{1b}[0m\u{1b}[38;5;208m\"\u{1b}[0m\u{1b}[38;5;231m:\u{1b}[0m\u{1b}[38;5;231m \u{1b}[0m\u{1b}[38;5;186m\"\u{1b}[0m\u{1b}[38;5;186mvalue\u{1b}[0m\u{1b}[38;5;186m\"\u{1b}[0m\u{1b}[38;5;231m}\u{1b}[0m")
        .stderr("");
}

#[test]
fn map_syntax_paths_and_ignored_suffix_work_together() {
    let tmp_dir = tempdir().expect("can create temporary directory");
    let root = tmp_dir.path().canonicalize().unwrap();
    let one = root.join("one");
    let two = root.join("two");
    let names = ["file.demo", "file.demo.bak", "file.demo.bak.old"];
    for directory in [&one, &two] {
        std::fs::create_dir(directory).unwrap();
        for name in names {
            std::fs::write(directory.join(name), b"{\"a\": 1}\n").unwrap();
        }
    }

    let stdout = |path: &Path, args: &[&str]| {
        let output = bat()
            .args([
                "--color=always",
                "--paging=never",
                "--style=plain",
                "--wrap=never",
                "--theme=Monokai Extended",
            ])
            .args(args)
            .arg(path)
            .assert()
            .success()
            .stderr("");
        output.get_output().stdout.clone()
    };
    let original = one.join("file.demo");
    let backup = one.join("file.demo.bak");
    let json = stdout(&backup, &["--language=JSON"]);
    let plain = stdout(&backup, &["--language=Plain Text"]);
    assert_ne!(json, plain);

    for pattern in [original.clone(), one.join("*.demo")] {
        let mapping = format!("--map-syntax={}:JSON", pattern.display());
        for name in names {
            assert_eq!(stdout(&one.join(name), &[&mapping]), json, "{name}");
        }
        assert_eq!(stdout(&two.join("file.demo.bak"), &[&mapping]), plain);
    }

    let mapping = format!("--map-syntax={}:JSON", original.display());
    for (args, expected) in [
        (["--map-syntax=*.demo:Plain Text", mapping.as_str()], &json),
        ([mapping.as_str(), "--map-syntax=*.demo:Plain Text"], &plain),
        (["--map-syntax=*.bak:Plain Text", mapping.as_str()], &plain),
    ] {
        assert_eq!(&stdout(&backup, &args), expected);
    }
}

#[test]
fn acknowledgements() {
    bat()
        .arg("--acknowledgements")
        .assert()
        .success()
        .stdout(
            // Just some sanity checking that avoids names of persons, except our own Keith Hall :)
            predicate::str::contains(
                "Copyright (c) 2018-2021 bat-developers (https://github.com/sharkdp/bat).",
            )
            .and(predicate::str::contains(
                "Copyright (c) 2012-2020 The Sublime CMake authors",
            ))
            .and(predicate::str::contains(
                "Copyright 2014-2015 SaltStack Team",
            ))
            .and(predicate::str::contains(
                "Copyright (c) 2013-present Dracula Theme",
            ))
            .and(predicate::str::contains(
                "## syntaxes/01_Packages/Rust/LICENSE.txt",
            ))
            .and(predicate::str::contains(
                "## syntaxes/02_Extra/http-request-response/LICENSE",
            ))
            .and(predicate::str::contains(
                "## themes/dracula-sublime/LICENSE",
            ))
            .and(predicate::str::contains("Copyright (c) 2017 b123400"))
            .and(predicate::str::contains("Copyright (c) 2021 Keith Hall"))
            .and(predicate::str::contains("Copyright 2014 Clams")),
        )
        .stderr("");
}

#[cfg(unix)] // Expected output assumed that tests are run on a Unix-like system
#[cfg(feature = "lessopen")]
#[test]
fn lessopen_file_piped() {
    bat()
        .env("LESSOPEN", "|echo File is %s")
        .arg("--lessopen")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("File is test.txt\n");
}

#[cfg(unix)] // Expected output assumed that tests are run on a Unix-like system
#[cfg(feature = "lessopen")]
#[test]
fn lessopen_stdin_piped() {
    bat()
        .env("LESSOPEN", "|cat")
        .arg("--lessopen")
        .write_stdin("hello world\n")
        .assert()
        .success()
        .stdout("hello world\n");
}

#[cfg(unix)] // Expected output assumed that tests are run on a Unix-like system
#[cfg(feature = "lessopen")]
#[test]
fn lessopen_and_lessclose_file_temp() {
    // This is mainly to test that $LESSCLOSE gets passed the correct file paths
    // In this case, the original file and the temporary file returned by $LESSOPEN
    bat()
        // Need a %s for $LESSOPEN to be valid
        .env("LESSOPEN", "echo empty.txt && echo %s >/dev/null")
        .env("LESSCLOSE", "echo lessclose: %s %s")
        .arg("--lessopen")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("lessclose: test.txt empty.txt\n");
}

#[cfg(unix)] // Expected output assumed that tests are run on a Unix-like system
#[cfg(feature = "lessopen")]
#[test]
fn lessopen_and_lessclose_file_piped() {
    // This is mainly to test that $LESSCLOSE gets passed the correct file paths
    // In these cases, the original file and a dash
    bat()
        // This test will not work properly if $LESSOPEN does not output anything
        .env("LESSOPEN", "|cat %s")
        .env("LESSCLOSE", "echo lessclose: %s %s")
        .arg("--lessopen")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\nlessclose: test.txt -\n");

    bat()
        .env("LESSOPEN", "||cat %s")
        .env("LESSCLOSE", "echo lessclose: %s %s")
        .arg("--lessopen")
        .arg("empty.txt")
        .assert()
        .success()
        .stdout("lessclose: empty.txt -\n");
}

#[cfg(unix)] // Expected output assumed that tests are run on a Unix-like system
#[cfg(feature = "lessopen")]
#[test]
fn lessopen_and_lessclose_stdin_temp() {
    // This is mainly to test that $LESSCLOSE gets passed the correct file paths
    // In this case, a dash and the temporary file returned by $LESSOPEN
    bat()
        // Need a %s for $LESSOPEN to be valid
        .env("LESSOPEN", "-echo empty.txt && echo %s >/dev/null")
        .env("LESSCLOSE", "echo lessclose: %s %s")
        .arg("--lessopen")
        .write_stdin("test.txt")
        .assert()
        .success()
        .stdout("lessclose: - empty.txt\n");
}

#[cfg(unix)] // Expected output assumed that tests are run on a Unix-like system
#[cfg(feature = "lessopen")]
#[test]
fn lessopen_and_lessclose_stdin_piped() {
    // This is mainly to test that $LESSCLOSE gets passed the correct file paths
    // In these cases, two dashes
    bat()
        // This test will not work properly if $LESSOPEN does not output anything
        // Need a %s for $LESSOPEN to be valid
        .env("LESSOPEN", "|-cat test.txt && echo %s >/dev/null")
        .env("LESSCLOSE", "echo lessclose: %s %s")
        .arg("--lessopen")
        .write_stdin("empty.txt")
        .assert()
        .success()
        .stdout("hello world\nlessclose: - -\n");

    bat()
        // Need a %s for $LESSOPEN to be valid
        .env("LESSOPEN", "||-cat empty.txt && echo %s >/dev/null")
        .env("LESSCLOSE", "echo lessclose: %s %s")
        .arg("--lessopen")
        .write_stdin("empty.txt")
        .assert()
        .success()
        .stdout("lessclose: - -\n");
}

#[cfg(unix)] // Expected output assumed that tests are run on a Unix-like system
#[cfg(feature = "lessopen")]
#[test]
fn lessopen_handling_empty_output_file() {
    bat()
        // Need a %s for $LESSOPEN to be valid
        .env("LESSOPEN", "|cat empty.txt && echo %s >/dev/null")
        .arg("--lessopen")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n");

    bat()
        // Need a %s for $LESSOPEN to be valid
        .env("LESSOPEN", "|cat nonexistent.txt && echo %s >/dev/null")
        .arg("--lessopen")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n");

    bat()
        // Need a %s for $LESSOPEN to be valid
        .env("LESSOPEN", "||cat empty.txt && echo %s >/dev/null")
        .arg("--lessopen")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("");

    bat()
        // Need a %s for $LESSOPEN to be valid
        .env("LESSOPEN", "||cat nonexistent.txt && echo %s >/dev/null")
        .arg("--lessopen")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n");
}

#[cfg(unix)] // Expected output assumed that tests are run on a Unix-like system
#[cfg(feature = "lessopen")]
#[test]
// FIXME
fn lessopen_handling_empty_output_stdin() {
    bat()
        // Need a %s for $LESSOPEN to be valid
        .env("LESSOPEN", "|-cat empty.txt && echo %s >/dev/null")
        .arg("--lessopen")
        .write_stdin("hello world\n")
        .assert()
        .success()
        .stdout("hello world\n");

    bat()
        // Need a %s for $LESSOPEN to be valid
        .env("LESSOPEN", "|-cat nonexistent.txt && echo %s >/dev/null")
        .arg("--lessopen")
        .write_stdin("hello world\n")
        .assert()
        .success()
        .stdout("hello world\n");

    bat()
        // Need a %s for $LESSOPEN to be valid
        .env("LESSOPEN", "||-cat empty.txt && echo %s >/dev/null")
        .arg("--lessopen")
        .write_stdin("hello world\n")
        .assert()
        .success()
        .stdout("");

    bat()
        // Need a %s for $LESSOPEN to be valid
        .env("LESSOPEN", "||-cat nonexistent.txt && echo %s >/dev/null")
        .arg("--lessopen")
        .write_stdin("hello world\n")
        .assert()
        .success()
        .stdout("hello world\n");
}

#[cfg(unix)] // Expected output assumed that tests are run on a Unix-like system
#[cfg(feature = "lessopen")]
#[test]
fn lessopen_uses_shell() {
    bat()
        .env("LESSOPEN", "|cat < %s")
        .arg("--lessopen")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n");
}

#[cfg(unix)]
#[cfg(feature = "lessopen")]
#[test]
fn do_not_use_lessopen_by_default() {
    bat()
        .env("LESSOPEN", "|echo File is %s")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n");
}

#[cfg(unix)]
#[cfg(feature = "lessopen")]
#[test]
fn do_not_use_lessopen_if_overridden() {
    bat()
        .env("LESSOPEN", "|echo File is %s")
        .arg("--lessopen")
        .arg("--no-lessopen")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n");
}

#[cfg(unix)]
#[cfg(feature = "lessopen")]
#[test]
fn lessopen_feature_works_with_busybox_less() {
    let less = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/mocked-pagers/busybox/less");
    let less = shell_words::quote(less.to_str().unwrap()).into_owned();

    // Both with the arguments chosen by bat and with custom arguments
    for pager in [less.clone(), format!("{less} -R")] {
        bat()
            .env("BAT_PAGER", pager)
            .arg("--paging=always")
            .arg("test.txt")
            .assert()
            .success()
            .stdout("hello world\n")
            .stderr("");
    }
}

#[cfg(unix)]
#[cfg(feature = "lessopen")]
#[test]
fn no_warning_about_invalid_lessopen_if_preprocessor_is_disabled() {
    for lessopen in ["", "|echo File is test.txt"] {
        bat()
            .env("LESSOPEN", lessopen)
            .arg("test.txt")
            .assert()
            .success()
            .stdout("hello world\n")
            .stderr("");

        bat()
            .env("LESSOPEN", lessopen)
            .arg("--lessopen")
            .arg("--no-lessopen")
            .arg("test.txt")
            .assert()
            .success()
            .stdout("hello world\n")
            .stderr("");
    }
}

#[cfg(unix)]
#[cfg(feature = "lessopen")]
#[test]
fn lessopen_validity() {
    bat()
        .env("LESSOPEN", "|echo File is test.txt")
        .arg("--lessopen")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n")
        .stderr("[bat warning]: LESSOPEN ignored: must contain exactly one %s\n");

    bat()
        .env("LESSOPEN", "|echo File is %s")
        .arg("--lessopen")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("File is test.txt\n")
        .stderr("");

    bat()
        .env("LESSOPEN", "|echo %s is %s")
        .arg("--lessopen")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n")
        .stderr("[bat warning]: LESSOPEN ignored: must contain exactly one %s\n");
}

// Regression test for issue #2520 and PR #2650
// Syntax highlighting should be the same regardless of
// --map-syntax' case or file extension's case
#[test]
fn highlighting_independant_from_map_syntax_case() {
    let expected = bat()
        .arg("-f")
        .arg("--map-syntax=*.config:JSON")
        .arg("map-syntax_case.Config")
        .assert()
        .get_output()
        .stdout
        .clone();

    bat()
        .arg("-f")
        .arg("--map-syntax=*.Config:JSON")
        .arg("map-syntax_case.Config")
        .assert()
        .success()
        .stdout(expected)
        .stderr("");
}

#[test]
fn map_syntax_target_syntax_case_insensitive() {
    let expected = bat()
        .arg("-f")
        .arg("--map-syntax=*.config:json")
        .arg("map-syntax_case.Config")
        .assert()
        .get_output()
        .stdout
        .clone();

    bat()
        .arg("-f")
        .arg("--map-syntax=*.config:json")
        .arg("map-syntax_case.Config")
        .assert()
        .success()
        .stdout(expected)
        .stderr("");
}

#[test]
fn strip_ansi_always_strips_ansi() {
    bat()
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("--strip-ansi=always")
        .write_stdin("\x1B[33mYellow\x1B[m")
        .assert()
        .success()
        .stdout("Yellow");
}

#[test]
fn strip_ansi_never_does_not_strip_ansi() {
    let output = String::from_utf8(
        bat()
            .arg("--style=plain")
            .arg("--decorations=always")
            .arg("--color=never")
            .arg("--strip-ansi=never")
            .write_stdin("\x1B[33mYellow\x1B[m")
            .assert()
            .success()
            .get_output()
            .stdout
            .clone(),
    )
    .expect("valid utf8");

    assert!(output.contains("\x1B[33mYellow"))
}

#[test]
fn strip_ansi_does_not_affect_simple_printer() {
    let output = String::from_utf8(
        bat()
            .arg("--style=plain")
            .arg("--decorations=never")
            .arg("--color=never")
            .arg("--strip-ansi=always")
            .write_stdin("\x1B[33mYellow\x1B[m")
            .assert()
            .success()
            .get_output()
            .stdout
            .clone(),
    )
    .expect("valid utf8");

    assert!(output.contains("\x1B[33mYellow"))
}

#[test]
fn strip_ansi_does_not_strip_when_show_nonprintable() {
    let output = String::from_utf8(
        bat()
            .arg("--style=plain")
            .arg("--decorations=never")
            .arg("--color=always")
            .arg("--strip-ansi=always")
            .arg("--show-nonprintable")
            .write_stdin("\x1B[33mY")
            .assert()
            .success()
            .get_output()
            .stdout
            .clone(),
    )
    .expect("valid utf8");

    assert!(output.contains("␛"))
}

#[test]
fn strip_ansi_auto_strips_ansi_when_detected_syntax_by_filename() {
    bat()
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("--strip-ansi=auto")
        .arg("--file-name=test.rs")
        .write_stdin("fn \x1B[33mYellow\x1B[m() -> () {}")
        .assert()
        .success()
        .stdout("fn Yellow() -> () {}");
}

#[test]
fn strip_ansi_auto_strips_ansi_when_provided_syntax_by_option() {
    bat()
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("--strip-ansi=auto")
        .arg("--language=rust")
        .write_stdin("fn \x1B[33mYellow\x1B[m() -> () {}")
        .assert()
        .success()
        .stdout("fn Yellow() -> () {}");
}

#[test]
fn strip_ansi_auto_does_not_strip_when_plain_text_by_filename() {
    let output = String::from_utf8(
        bat()
            .arg("--style=plain")
            .arg("--decorations=always")
            .arg("--color=never")
            .arg("--strip-ansi=auto")
            .arg("--file-name=ansi.txt")
            .write_stdin("\x1B[33mYellow\x1B[m")
            .assert()
            .success()
            .get_output()
            .stdout
            .clone(),
    )
    .expect("valid utf8");

    assert!(output.contains("\x1B[33mYellow"))
}

#[test]
fn strip_ansi_auto_does_not_strip_ansi_when_plain_text_by_option() {
    let output = String::from_utf8(
        bat()
            .arg("--style=plain")
            .arg("--decorations=always")
            .arg("--color=never")
            .arg("--strip-ansi=auto")
            .arg("--language=txt")
            .write_stdin("\x1B[33mYellow\x1B[m")
            .assert()
            .success()
            .get_output()
            .stdout
            .clone(),
    )
    .expect("valid utf8");

    assert!(output.contains("\x1B[33mYellow"))
}

#[test]
fn sanitize_keeps_escape_sequence_text() {
    bat()
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("--sanitize=always")
        .write_stdin("\x1B[33mYellow\x1B[m")
        .assert()
        .success()
        .stdout("\u{FFFD}[33mYellow\u{FFFD}[m");
}

#[test]
fn sanitize_substitutes_osc_clipboard_hijack() {
    // OSC 52 sets the system clipboard. A file containing this would silently
    // overwrite the user's clipboard if displayed unfiltered.
    bat()
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("--sanitize=always")
        .write_stdin("safe\x1B]52;c;cm0=\x07payload")
        .assert()
        .success()
        .stdout("safe\u{FFFD}]52;c;cm0=\u{FFFD}payload");
}

#[test]
fn sanitize_substitutes_osc_8_hyperlink_spoof() {
    // OSC 8 hyperlinks let displayed text point to an arbitrary URL.
    bat()
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("--sanitize=always")
        .write_stdin("\x1B]8;;https://evil.example\x07click here\x1B]8;;\x07")
        .assert()
        .success()
        .stdout("\u{FFFD}]8;;https://evil.example\u{FFFD}click here\u{FFFD}]8;;\u{FFFD}");
}

#[test]
fn sanitize_substitutes_window_title_injection() {
    // OSC 0/1/2 set the terminal window title.
    bat()
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("--sanitize=always")
        .write_stdin("hello\x1B]0;evil-title\x07world")
        .assert()
        .success()
        .stdout("hello\u{FFFD}]0;evil-title\u{FFFD}world");
}

#[test]
fn sanitize_substitutes_8bit_csi() {
    // 8-bit CSI introducer (U+009B) is the single-codepoint equivalent of ESC [.
    bat()
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("--sanitize=always")
        .write_stdin("a\u{9B}31mRED\u{9B}0mb")
        .assert()
        .success()
        .stdout("a\u{FFFD}31mRED\u{FFFD}0mb");
}

#[test]
fn sanitize_substitutes_bare_cr() {
    // Bare CR (not part of CRLF) is the line-overwrite forgery vector.
    bat()
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("--sanitize=always")
        .write_stdin("safe\rEVIL")
        .assert()
        .success()
        .stdout("safe\u{FFFD}EVIL");
}

#[test]
fn sanitize_preserves_crlf() {
    bat()
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("--sanitize=always")
        .write_stdin("line1\r\nline2\r\n")
        .assert()
        .success()
        .stdout("line1\r\nline2\r\n");
}

#[test]
fn sanitize_substitutes_bidi_controls() {
    // Trojan-Source attack (CVE-2021-42574): U+202E (RLO) reorders display.
    bat()
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("--sanitize=always")
        .write_stdin("admin\u{202E}check")
        .assert()
        .success()
        .stdout("admin\u{FFFD}check");
}

#[test]
fn sanitize_substitutes_zero_width() {
    // Zero-width chars allow invisible content / identifier confusion.
    bat()
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("--sanitize=always")
        .write_stdin("ad\u{200B}min")
        .assert()
        .success()
        .stdout("ad\u{FFFD}min");
}

#[test]
fn sanitize_preserves_form_feed_in_source() {
    // FF (U+000C) is used as a section separator in C source and Emacs Lisp.
    bat()
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("--sanitize=always")
        .write_stdin("section1\x0Csection2")
        .assert()
        .success()
        .stdout("section1\x0Csection2");
}

#[test]
fn sanitize_preserves_unicode_text() {
    bat()
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("--sanitize=always")
        .write_stdin("snowman ☃ CJK 漢字 emoji 🦀")
        .assert()
        .success()
        .stdout("snowman ☃ CJK 漢字 emoji 🦀");
}

#[test]
fn sanitize_always_sanitizes_piped_output() {
    bat()
        .arg("--sanitize=always")
        .write_stdin("safe\rEVIL\n\x1B[33mYellow\n")
        .assert()
        .success()
        .stdout("safe\u{FFFD}EVIL\n\u{FFFD}[33mYellow\n");
}

#[test]
fn sanitize_always_decodes_piped_output() {
    for file in ["test_BOM.txt", "test_UTF-16LE.txt"] {
        bat()
            .arg("--sanitize=always")
            .arg(file)
            .assert()
            .success()
            .stdout("hello world\n");
    }
}

#[test]
fn sanitize_auto_does_not_sanitize_piped_output() {
    bat()
        .arg("--sanitize=auto")
        .write_stdin("safe\rEVIL\n\x1B[33mYellow\n")
        .assert()
        .success()
        .stdout("safe\rEVIL\n\x1B[33mYellow\n");
}

#[cfg(unix)]
#[test]
fn sanitize_auto_sanitizes_plain_text_on_terminal() {
    let OpenptyResult { master, slave } = openpty(None, None).unwrap();
    let mut master = File::from(master);
    // Keep a slave open until the output is read: macOS discards unread PTY
    // output when the last slave closes.
    let slave = File::from(slave);
    let mut child = bat_raw_command()
        .args([
            "--paging=never",
            "--color=never",
            "--theme=ansi",
            "--style=plain",
            "--sanitize=auto",
            "regression_tests/issue_2541.txt",
        ])
        .stdin(Stdio::null())
        .stdout(slave.try_clone().unwrap())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();

    if child.wait_timeout(CHILD_WAIT_TIMEOUT).unwrap().is_none() {
        child.kill().unwrap();
        child.wait().unwrap();
        panic!("bat did not exit");
    }
    let output = child.wait_with_output().unwrap();
    assert!(output.status.success());
    assert!(output.stderr.is_empty());

    let stdout = read_pty_output(&mut master);
    assert_eq!(
        String::from_utf8(stdout).unwrap(),
        "\u{FFFD}]8;;http://example.com\u{FFFD}\\This is a link\u{FFFD}]8;;\u{FFFD}\\n"
    );
}

// Tests that style components can be removed with `-component`.
#[test]
fn style_components_can_be_removed() {
    bat()
        .arg({
            #[cfg(not(feature = "git"))]
            {
                "--style=full,-grid"
            }
            #[cfg(feature = "git")]
            {
                "--style=full,-grid,-changes"
            }
        })
        .arg("--decorations=always")
        .arg("--color=never")
        .write_stdin("test")
        .assert()
        .success()
        .stdout("     STDIN\n     Size: -\n   1 test\n")
        .stderr("");
}

// Tests that style components are chosen based on the rightmost `--style` argument.
#[test]
fn style_components_can_be_overidden() {
    bat()
        .arg("--style=full")
        .arg("--style=header,numbers")
        .arg("--decorations=always")
        .arg("--color=never")
        .write_stdin("test")
        .assert()
        .success()
        .stdout("     STDIN\n   1 test\n")
        .stderr("");
}

// Tests that style components can be merged across multiple `--style` arguments.
#[test]
fn style_components_will_merge() {
    bat()
        .arg("--style=header,grid")
        .arg("--style=-grid,+numbers")
        .arg("--decorations=always")
        .arg("--color=never")
        .write_stdin("test")
        .assert()
        .success()
        .stdout("     STDIN\n   1 test\n")
        .stderr("");
}

// Tests that style components can be merged with the `BAT_STYLE` environment variable.
#[test]
fn style_components_will_merge_with_env_var() {
    bat()
        .env("BAT_STYLE", "header,grid")
        .arg("--style=-grid,+numbers")
        .arg("--decorations=always")
        .arg("--color=never")
        .write_stdin("test")
        .assert()
        .success()
        .stdout("     STDIN\n   1 test\n")
        .stderr("");
}

// Tests that a style made only of modifiers builds on the default style, even when not writing to a terminal.
#[test]
fn style_modifiers_build_on_default_style_when_piped() {
    bat()
        .arg("--style=-grid")
        .arg("--decorations=always")
        .arg("--color=never")
        .write_stdin("test")
        .assert()
        .success()
        .stdout("     STDIN\n   1 test\n")
        .stderr("");
}

// Test for https://github.com/sharkdp/bat/issues/3526
#[test]
fn plain_with_sized_terminal_width() {
    bat()
        .arg("--plain")
        .arg("--terminal-width=6")
        .arg("--decorations=always")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello \nworld\n")
        .stderr("");
}

#[test]
fn quiet_empty_suppresses_output_on_empty_stdin() {
    bat()
        .arg("--quiet-empty")
        .write_stdin("")
        .assert()
        .success()
        .stdout("");
}

#[test]
fn quiet_empty_does_not_affect_non_empty_input() {
    bat()
        .arg("--quiet-empty")
        .write_stdin("hello\n")
        .assert()
        .success()
        .stdout("hello\n");
}

#[test]
fn quiet_empty_suppresses_output_on_empty_file() {
    bat()
        .arg("--quiet-empty")
        .arg("empty.txt")
        .assert()
        .success()
        .stdout("");
}

#[test]
fn quiet_empty_no_padding_before_first_printed_file() {
    bat()
        .arg("--quiet-empty")
        .arg("--decorations=always")
        .arg("--style=header")
        .arg("empty.txt")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout("File: single-line.txt\nSingle Line\n")
        .stderr("");
}

#[test]
fn quiet_empty_no_rule_before_first_printed_file() {
    bat()
        .arg("--quiet-empty")
        .arg("--decorations=always")
        .arg("--style=header,rule")
        .arg("--terminal-width=80")
        .arg("empty.txt")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout("File: single-line.txt\nSingle Line\n")
        .stderr("");
}

#[test]
fn quiet_empty_keeps_padding_between_printed_files() {
    bat()
        .arg("--quiet-empty")
        .arg("--decorations=always")
        .arg("--style=header")
        .arg("test.txt")
        .arg("empty.txt")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout("File: test.txt\nhello world\n\nFile: single-line.txt\nSingle Line\n")
        .stderr("");
}

#[test]
fn no_rule_before_first_printed_file_after_empty_file() {
    bat()
        .arg("--decorations=always")
        .arg("--style=rule")
        .arg("--terminal-width=80")
        .arg("empty.txt")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout("Single Line\n")
        .stderr("");
}

#[test]
fn rule_between_printed_files_around_empty_file() {
    bat()
        .arg("--decorations=always")
        .arg("--style=rule")
        .arg("--terminal-width=80")
        .arg("test.txt")
        .arg("empty.txt")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout(
            "\
hello world
────────────────────────────────────────────────────────────────────────────────
Single Line
",
        )
        .stderr("");
}

#[test]
fn cache_help_shows_help_message() {
    // Test that `bat cache --help` works (fixes #3560)
    // Run in cache_source directory which doesn't have a file named "cache"
    bat_with_config()
        .current_dir(Path::new(EXAMPLES_DIR).join("cache_source"))
        .arg("cache")
        .arg("--help")
        .assert()
        .success()
        .stdout(predicate::str::contains(
            "Modify the syntax-definition and theme cache",
        ))
        .stdout(predicate::str::contains("--build"))
        .stdout(predicate::str::contains("--clear"));
}

#[test]
fn cache_without_arguments_shows_help_message() {
    bat_with_config()
        .current_dir(Path::new(EXAMPLES_DIR).join("cache_source"))
        .arg("cache")
        .assert()
        .success()
        .stdout(predicate::str::contains(
            "Modify the syntax-definition and theme cache",
        ))
        .stderr("");
}

#[test]
fn unbuffered_flag_is_accepted() {
    bat()
        .arg("--unbuffered")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n");
}

#[test]
fn unbuffered_mode_disables_line_numbers() {
    // When --unbuffered is used, line numbers should be auto-disabled even if requested
    bat()
        .arg("--unbuffered")
        .arg("--style=numbers")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("test.txt")
        .assert()
        .success()
        .stdout(predicate::str::starts_with("   1").not());
}

#[test]
fn unbuffered_mode_plain_output() {
    bat()
        .arg("--unbuffered")
        .arg("--color=never")
        .arg("--decorations=never")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("hello world\n");
}

#[test]
fn word_wrap_breaks_at_word_boundaries() {
    bat()
        .arg("word-wrap.txt")
        .arg("--wrap=word")
        .arg("--terminal-width=40")
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .assert()
        .success()
        .stdout(
            "\
The quick brown fox jumps over the lazy
dog and then runs away
superlongwordthatdefinitelyexceedstheter
minalwidthandshouldfallbacktocharacterwr
apping
short words here
",
        );
}

#[test]
fn word_wrap_with_line_numbers() {
    bat()
        .arg("word-wrap.txt")
        .arg("--wrap=word")
        .arg("--terminal-width=40")
        .arg("--style=numbers")
        .arg("--decorations=always")
        .arg("--color=never")
        .assert()
        .success()
        .stdout(
            "   1 The quick brown fox jumps over the
     lazy dog and then runs away
   2 superlongwordthatdefinitelyexceedst
     heterminalwidthandshouldfallbacktoc
     haracterwrapping
   3 short words here
",
        );
}

#[test]
fn word_wrap_short_line_no_wrap() {
    bat()
        .arg("--wrap=word")
        .arg("--terminal-width=80")
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .arg("single-line.txt")
        .assert()
        .success()
        .stdout("Single Line\n");
}

/// Removes the SGR escape sequences (`ESC [ ... m`) from bat's output.
fn without_sgr_sequences(output: &[u8]) -> String {
    let output = std::str::from_utf8(output).expect("output is valid UTF-8");
    let mut parts = output.split('\x1b');
    let mut text = parts.next().unwrap_or_default().to_owned();
    for part in parts {
        let sequence = part.strip_prefix('[').expect("CSI sequence");
        text.push_str(&sequence[sequence.find('m').expect("SGR sequence") + 1..]);
    }
    text
}

#[test]
fn word_wrap_breaks_at_whitespace_before_an_escape_sequence() {
    let output = bat()
        .arg("--wrap=word")
        .arg("--terminal-width=8")
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .write_stdin("hello \x1b[1mworld\x1b[0m\n")
        .assert()
        .success();

    assert_eq!(
        without_sgr_sequences(&output.get_output().stdout),
        "hello\nworld\n"
    );
}

#[test]
fn word_wrap_breaks_at_whitespace_in_an_earlier_highlighted_token() {
    let output = bat()
        .arg("--wrap=word")
        .arg("--terminal-width=30")
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=always")
        .arg("--language=rust")
        .write_stdin("let quick_brown = fox_jumps(over, the, lazy_dog);\n")
        .assert()
        .success();

    assert_eq!(
        without_sgr_sequences(&output.get_output().stdout),
        "let quick_brown =\nfox_jumps(over, the,\nlazy_dog);\n"
    );
}

#[test]
fn word_wrap_drops_whitespace_that_overflows_the_line() {
    bat()
        .arg("--wrap=word")
        .arg("--terminal-width=5")
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .write_stdin("hello world\n")
        .assert()
        .success()
        .stdout("hello\nworld\n");
}

#[test]
fn word_wrap_drops_all_whitespace_at_the_break() {
    bat()
        .arg("--wrap=word")
        .arg("--terminal-width=5")
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .write_stdin("hello  world\n")
        .assert()
        .success()
        .stdout("hello\nworld\n");
}

#[test]
fn word_wrap_drops_whitespace_when_a_whitespace_run_crosses_the_break() {
    // The first space fits on the line, the second overflows it. Both belong to
    // the whitespace run at the break, so neither may be printed.
    bat()
        .arg("--wrap=word")
        .arg("--terminal-width=6")
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .write_stdin("hello  world\n")
        .assert()
        .success()
        .stdout("hello\nworld\n");
}

#[test]
fn word_wrap_does_not_leave_trailing_whitespace_before_a_break() {
    bat()
        .arg("--wrap=word")
        .arg("--terminal-width=5")
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .write_stdin("a  b  c\n")
        .assert()
        .success()
        .stdout("a  b\nc\n");
}

#[test]
fn word_wrap_breaks_a_wide_word_that_does_not_fit_after_the_whitespace() {
    bat()
        .arg("--wrap=word")
        .arg("--terminal-width=4")
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .write_stdin("a \u{65e5}\u{672c}\u{8a9e}\n")
        .assert()
        .success()
        .stdout("a\n\u{65e5}\u{672c}\n\u{8a9e}\n");
}

#[test]
fn word_wrap_keeps_leading_indentation_before_a_wide_first_word() {
    bat()
        .arg("--wrap=word")
        .arg("--terminal-width=20")
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .write_stdin("        someLongIdentifierValue\n")
        .assert()
        .success()
        .stdout("        someLongIden\ntifierValue\n");
}

#[test]
fn word_wrap_keeps_leading_indentation_with_line_numbers() {
    bat()
        .arg("--wrap=word")
        .arg("--terminal-width=24")
        .arg("--style=numbers")
        .arg("--decorations=always")
        .arg("--color=never")
        .write_stdin("line one\n        someLongIdentifierValue\nline three\n")
        .assert()
        .success()
        .stdout("   1 line one\n   2         someLongIde\n     ntifierValue\n   3 line three\n");
}

#[test]
fn word_wrap_keeps_leading_indentation_when_wrapping_at_word_boundaries() {
    bat()
        .arg("--wrap=word")
        .arg("--terminal-width=20")
        .arg("--tabs=4")
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("--color=never")
        .write_stdin("    hello world foo bar\n\thello world foo bar\n")
        .assert()
        .success()
        .stdout("    hello world foo\nbar\n    hello world foo\nbar\n");
}

#[cfg(unix)]
#[cfg(feature = "git")]
fn setup_diff_test_repo() -> tempfile::TempDir {
    use std::process::Command;

    let dir = tempfile::tempdir().expect("can create temporary directory");
    let repo = dir.path();

    // Initialize a git repo and commit a file
    Command::new("git")
        .args(["init"])
        .current_dir(repo)
        .output()
        .expect("git init");

    Command::new("git")
        .args(["config", "user.email", "test@test.com"])
        .current_dir(repo)
        .output()
        .expect("git config email");

    Command::new("git")
        .args(["config", "user.name", "Test"])
        .current_dir(repo)
        .output()
        .expect("git config name");

    std::fs::write(repo.join("test.txt"), "line 1\nline 2\nline 3\n").expect("can write test file");

    Command::new("git")
        .args(["add", "test.txt"])
        .current_dir(repo)
        .output()
        .expect("git add");

    Command::new("git")
        .args(["commit", "-m", "initial"])
        .current_dir(repo)
        .output()
        .expect("git commit");

    // Modify the file so --diff has something to show
    std::fs::write(
        repo.join("test.txt"),
        "line 1\nline 2 modified\nline 3\nline 4 added\n",
    )
    .expect("can write modified test file");

    dir
}

#[cfg(feature = "git")]
#[test]
fn diff_uses_the_lines_of_the_file_with_a_git_filter() {
    use std::process::Command;

    let dir = tempfile::tempdir().expect("can create temporary directory");
    let repo = dir.path().join("repo");
    std::fs::create_dir(&repo).expect("can create repo directory");

    // Like Git LFS, store something with other lines than the file: all lines joined into one.
    let git_config = dir.path().join("gitconfig");
    std::fs::write(
        &git_config,
        r#"[user]
    name = Test
    email = test@test.test
[filter "join"]
    clean = tr '\\n' ' '
    smudge = tr ' ' '\\n'
"#,
    )
    .expect("can write git config");
    // `GIT_CONFIG_GLOBAL` needs Git 2.32.
    let include = format!("include.path={}", git_config.display());
    let git = |args: &[&str]| {
        let output = Command::new("git")
            .args(["-c", &include])
            .args(args)
            .current_dir(&repo)
            .output()
            .expect("git command can run");
        assert!(output.status.success(), "git {args:?} failed: {output:?}");
        output.stdout
    };
    git(&["init"]);
    std::fs::write(repo.join(".gitattributes"), "*.txt filter=join -text\n")
        .expect("can write attributes");
    std::fs::write(repo.join("test.txt"), "one\ntwo\nthree\nfour\n").expect("can write file");
    // Two folders with attributes of their own: one without the filter, one with it for more files.
    for (folder, file, attributes) in [
        ("plain", "plain.txt", "*.txt -filter\n"),
        ("docs", "docs.md", "*.md filter=join -text\n"),
    ] {
        let folder = repo.join(folder);
        std::fs::create_dir(&folder).expect("can create directory");
        std::fs::write(folder.join(".gitattributes"), attributes).expect("can write attributes");
        std::fs::write(folder.join(file), "one\ntwo\nthree\nfour\n").expect("can write file");
    }
    git(&["add", "."]);
    git(&["commit", "-m", "initial"]);
    assert_eq!(git(&["show", ":test.txt"]), b"one two three four ");
    assert_eq!(
        git(&["show", ":plain/plain.txt"]),
        b"one\ntwo\nthree\nfour\n"
    );
    assert_eq!(git(&["show", ":docs/docs.md"]), b"one two three four ");

    let bat_diff = |files: &[&str]| {
        bat()
            .current_dir(&repo)
            .env("GIT_CONFIG_GLOBAL", &git_config)
            .args(["--diff", "--diff-context=0", "--color=never"])
            .args(["--decorations=always", "--style=numbers,changes"])
            .args(files)
            .assert()
            .success()
            .stderr("")
    };
    bat_diff(&["test.txt"]).stdout("");

    std::fs::write(repo.join("test.txt"), "one\ntwo\nTHREE\nfour\n").expect("can write file");
    bat_diff(&["test.txt"]).stdout("   3 ~ THREE\n");

    // Nothing may carry over from one file to the next
    std::fs::write(repo.join("plain/plain.txt"), "one\ntwo\nthree\nFOUR\n")
        .expect("can write file");
    std::fs::write(repo.join("docs/docs.md"), "one\nTWO\nthree\nfour\n").expect("can write file");
    bat_diff(&["test.txt", "plain/plain.txt", "docs/docs.md", "test.txt"])
        .stdout("   3 ~ THREE\n   4 ~ FOUR\n   2 ~ TWO\n   3 ~ THREE\n");
}

#[cfg(unix)]
#[cfg(feature = "git")]
#[test]
fn diff_no_padding_before_first_changed_file() {
    use std::process::Command;

    let repo = setup_diff_test_repo();

    // A committed file without changes is skipped by --diff, so the first file that is printed
    // must not be preceded by the padding that separates files.
    std::fs::write(repo.path().join("clean.txt"), "unchanged\n").expect("can write clean file");
    for args in [&["add", "clean.txt"][..], &["commit", "-m", "clean"][..]] {
        Command::new("git")
            .args(args)
            .current_dir(repo.path())
            .output()
            .expect("git");
    }

    bat()
        .current_dir(repo.path())
        .arg("--diff")
        .arg("--color=never")
        .arg("--decorations=always")
        .arg("--style=header")
        .arg("clean.txt")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("File: test.txt\nline 1\nline 2 modified\nline 3\nline 4 added\n")
        .stderr("");
}

#[cfg(unix)]
#[cfg(feature = "git")]
#[test]
fn diff_plain_preserves_change_markers() {
    let repo = setup_diff_test_repo();

    // With --diff --plain, output should contain the change marker column
    // but not other decorations like line numbers or grid
    let output = bat()
        .current_dir(repo.path())
        .arg("--diff")
        .arg("--plain")
        .arg("--color=never")
        .arg("--decorations=always")
        .arg("test.txt")
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    let stdout = std::str::from_utf8(&output).expect("valid utf-8");

    // The output should contain the modified and added lines
    assert!(
        stdout.contains("line 2 modified"),
        "diff plain output should contain modified line, got: {stdout}"
    );
    assert!(
        stdout.contains("line 4 added"),
        "diff plain output should contain added line, got: {stdout}"
    );

    // Should NOT contain line numbers (a decoration that --plain disables)
    assert!(
        !stdout.contains("   1"),
        "diff plain output should not contain line numbers, got: {stdout}"
    );
}

#[cfg(unix)]
#[cfg(feature = "git")]
#[test]
fn diff_plain_does_not_show_grid_or_header() {
    let repo = setup_diff_test_repo();

    let output = bat()
        .current_dir(repo.path())
        .arg("--diff")
        .arg("--plain")
        .arg("--color=never")
        .arg("--decorations=always")
        .arg("--terminal-width=80")
        .arg("test.txt")
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    let stdout = std::str::from_utf8(&output).expect("valid utf-8");

    // Grid lines use box-drawing characters
    assert!(
        !stdout.contains('─'),
        "diff plain output should not contain grid lines, got: {stdout}"
    );
    assert!(
        !stdout.contains('│'),
        "diff plain output should not contain grid separators, got: {stdout}"
    );

    // Header shows "File: <filename>"
    assert!(
        !stdout.contains("File:"),
        "diff plain output should not contain file header, got: {stdout}"
    );
}

#[cfg(unix)]
#[cfg(feature = "git")]
#[test]
fn plain_without_diff_still_works() {
    let repo = setup_diff_test_repo();

    // --plain without --diff should output file content with no decorations at all
    bat()
        .current_dir(repo.path())
        .arg("--plain")
        .arg("--color=never")
        .arg("--decorations=always")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("line 1\nline 2 modified\nline 3\nline 4 added\n");
}

#[cfg(unix)]
#[cfg(feature = "git")]
#[test]
fn diff_skips_files_without_git_information() {
    let repo = setup_diff_test_repo();
    std::fs::write(repo.path().join("untracked.txt"), "new 1\nnew 2\n")
        .expect("can write untracked file");

    let outside = tempfile::tempdir().expect("can create temporary directory");
    let outside_file = outside.path().join("outside.txt");
    std::fs::write(&outside_file, "outside\n").expect("can write file outside the repo");

    // Neither an untracked file nor a file outside a Git repository has
    // changes to show, so --diff skips them like unmodified files.
    for file in [repo.path().join("untracked.txt"), outside_file] {
        bat()
            .current_dir(repo.path())
            .arg("--diff")
            .arg("--color=never")
            .arg("--decorations=always")
            .arg(&file)
            .assert()
            .success()
            .stdout("");
    }

    // A modified file passed alongside them is still shown.
    bat()
        .current_dir(repo.path())
        .arg("--diff")
        .arg("--style=plain")
        .arg("--color=never")
        .arg("--decorations=always")
        .arg("untracked.txt")
        .arg("test.txt")
        .assert()
        .success()
        .stdout("line 1\nline 2 modified\nline 3\nline 4 added\n");
}

#[test]
fn tcl_shebang_detection_tclsh() {
    bat()
        .arg("--color=always")
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("regression_tests/issue_3647_tclsh")
        .assert()
        .success();
}

#[test]
fn tcl_shebang_detection_wish() {
    bat()
        .arg("--color=always")
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("regression_tests/issue_3647_wish")
        .assert()
        .success();
}

#[test]
fn tcl_shebang_detection_expect() {
    bat()
        .arg("--color=always")
        .arg("--style=plain")
        .arg("--decorations=always")
        .arg("regression_tests/issue_3647_expect")
        .assert()
        .success();
}

#[test]
fn ignored_suffix_enables_first_line_detection() {
    // A shebang shell script saved with a `.txt` extension is Plain Text by
    // default (the extension wins). With `--ignored-suffix .txt` the suffix is
    // stripped before detection, so it falls back to the first line and is
    // highlighted exactly as if its language were forced to bash. See #2745.
    let fixture = "regression_tests/issue_2745.txt";
    let common = ["--color=always", "--decorations=never", "--style=plain"];

    let stdout = |args: &[&str]| -> Vec<u8> {
        let assert = bat()
            .args(common)
            .args(args)
            .arg(fixture)
            .assert()
            .success();
        assert.get_output().stdout.clone()
    };

    let forced_bash = stdout(&["--language", "bash"]);
    let with_ignored_suffix = stdout(&["--ignored-suffix", ".txt"]);
    let default = stdout(&[]);

    // The fixture really is being highlighted (forcing bash is not a no-op).
    assert!(
        forced_bash.windows(2).any(|w| w == b"\x1b["),
        "forced-bash output should contain ANSI color codes"
    );
    // With the ignored suffix, detection matches forced bash highlighting...
    assert_eq!(with_ignored_suffix, forced_bash);
    // ...while the default (extension wins) stays plain and differs.
    assert_ne!(default, forced_bash);
}

#[test]
fn show_all_tab_placeholder_is_bounded_by_the_terminal_width() {
    // `--tabs` accepts a u32. Expanding a tab used to reserve a placeholder of
    // that many columns, so a large value made bat abort with an allocation
    // failure (OOM) for a single tab.
    let output = bat()
        .arg("-A")
        .arg("--tabs=4000000000")
        .arg("--terminal-width=80")
        .arg("--paging=never")
        .write_stdin("a\tb\n")
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    let text = from_utf8(&output).expect("valid UTF-8");
    assert!(text.starts_with("a\u{251c}"), "unexpected output: {text:?}");
    assert!(
        text.ends_with("\u{2524}b\u{240a}\n"),
        "unexpected output: {text:?}"
    );
    // The placeholder fills the terminal width and nothing more: 'a', the
    // placeholder, 'b' and the visible line feed ('-A' shows it as U+240A).
    assert_eq!(text.trim_end_matches('\n').chars().count(), 1 + 80 + 1 + 1);
}

#[test]
fn show_all_tab_placeholder_respects_tabs_option() {
    bat()
        .arg("-A")
        .arg("--tabs=4")
        .arg("--paging=never")
        .write_stdin("a\tb\n")
        .assert()
        .success()
        .stdout("a\u{251c}\u{2500}\u{2524}b\u{240a}\n");
}

#[test]
fn tabs_expansion_is_bounded_by_the_terminal_width() {
    // `--tabs` accepts a u32. Without `-A`, a tab was expanded to the full
    // value, so a large `--tabs` value made bat allocate gigabytes for a
    // single tab and get OOM-killed.
    let output = bat()
        .args([
            "--tabs=10000000",
            "--terminal-width=80",
            "--style=plain",
            "--decorations=always",
            "--color=never",
            "--wrap=never",
            "--paging=never",
        ])
        .write_stdin("a\tb\n")
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();

    assert!(
        output.len() < 1000,
        "a single tab expanded to {} bytes",
        output.len()
    );
    // The tab is capped at the terminal width: 'a', 80 spaces, 'b'.
    let text = from_utf8(&output).expect("valid UTF-8");
    assert_eq!(text, format!("a{}b\n", " ".repeat(80)));
}
