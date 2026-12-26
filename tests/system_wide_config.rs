use predicates::{prelude::predicate, str::PredicateStrExt};

mod utils;
use utils::command::bat_with_config;

#[cfg(unix)]
#[test]
fn missing_non_utf8_config_path_overrides_config_dir() {
    use std::ffi::OsStr;
    use std::os::unix::ffi::OsStrExt;

    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("config"), "--line-range=2\n").unwrap();
    let path = dir.path().join(OsStr::from_bytes(b"missing-\xff.conf"));

    bat_with_config()
        .env("BAT_CONFIG_DIR", dir.path())
        .env("BAT_CONFIG_PATH", path)
        .arg("--paging=never")
        .write_stdin("one\ntwo\n")
        .assert()
        .success()
        .stdout("one\ntwo\n");
}

// This test is ignored, as it needs a special system wide config put into place.
// In order to run this tests, use `cargo test --test system_wide_config -- --ignored`
#[test]
#[ignore]
fn use_systemwide_config() {
    bat_with_config()
        .arg("test.txt")
        .assert()
        .success()
        .stdout(predicate::eq("dummy-pager-from-system-config\n").normalize());
}

// This test is ignored, as it needs a special system wide config put into place
// In order to run this tests, use `cargo test --test system_wide_config -- --ignored`
#[test]
#[ignore]
fn config_overrides_system_config() {
    bat_with_config()
        .env("BAT_CONFIG_PATH", "bat.conf")
        .arg("test.txt")
        .assert()
        .success()
        .stdout(predicate::eq("dummy-pager-from-config\n").normalize());
}
