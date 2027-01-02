use std::env;
use std::path::{Path, PathBuf};

use etcetera::BaseStrategy;
use once_cell::sync::Lazy;

/// Wrapper for 'etcetera' that checks BAT_CACHE_PATH and BAT_CONFIG_DIR, then XDG_CACHE_HOME and
/// XDG_CONFIG_HOME (including on Windows), and falls back to the Windows known folder locations on
/// Windows & the XDG Base Directory Specification everywhere else.
pub struct BatProjectDirs {
    cache_dir: PathBuf,
    config_dir: PathBuf,
}

/// Reads a directory from an environment variable. An empty value is treated as unset, because an
/// empty path would refer to the current directory.
fn dir_from_env(key: &str) -> Option<PathBuf> {
    env::var_os(key)
        .filter(|dir| !dir.is_empty())
        .map(PathBuf::from)
}

fn resolve_dir(bat_env: &str, xdg_env: &str, fallback: &Path) -> PathBuf {
    if let Some(dir) = dir_from_env(bat_env) {
        return dir;
    }

    // etcetera uses the Windows known-folder strategy on Windows and ignores XDG_* variables.
    if cfg!(windows) {
        if let Some(dir) = dir_from_env(xdg_env) {
            return dir.join("bat");
        }
    }

    fallback.join("bat")
}

impl BatProjectDirs {
    fn new() -> Option<BatProjectDirs> {
        let basedirs = etcetera::choose_base_strategy().ok()?;

        let cache_dir = resolve_dir("BAT_CACHE_PATH", "XDG_CACHE_HOME", &basedirs.cache_dir());
        let config_dir = resolve_dir("BAT_CONFIG_DIR", "XDG_CONFIG_HOME", &basedirs.config_dir());

        Some(BatProjectDirs {
            cache_dir,
            config_dir,
        })
    }

    pub fn cache_dir(&self) -> &Path {
        &self.cache_dir
    }

    pub fn config_dir(&self) -> &Path {
        &self.config_dir
    }
}

pub static PROJECT_DIRS: Lazy<BatProjectDirs> =
    Lazy::new(|| BatProjectDirs::new().expect("Could not get home directory"));
