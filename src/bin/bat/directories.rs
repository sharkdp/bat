use std::env;
use std::path::{Path, PathBuf};

use etcetera::BaseStrategy;
use once_cell::sync::Lazy;

/// Wrapper for 'etcetera' that checks BAT_CACHE_PATH and BAT_CONFIG_DIR and falls back to the
/// Windows known folder locations on Windows & the XDG Base Directory Specification everywhere else.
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

impl BatProjectDirs {
    fn new() -> Option<BatProjectDirs> {
        let basedirs = etcetera::choose_base_strategy().ok()?;

        // Checks whether or not `$BAT_CACHE_PATH` is set. If it isn't, set the cache dir to our
        // system's default cache home.
        let cache_dir = if let Some(cache_dir) = dir_from_env("BAT_CACHE_PATH") {
            cache_dir
        } else {
            basedirs.cache_dir().join("bat")
        };

        // Checks whether or not `$BAT_CONFIG_DIR` is set. If it isn't, set the config dir to our
        // system's default configuration home.
        let config_dir = if let Some(config_dir) = dir_from_env("BAT_CONFIG_DIR") {
            config_dir
        } else {
            basedirs.config_dir().join("bat")
        };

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
