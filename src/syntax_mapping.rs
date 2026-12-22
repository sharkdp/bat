use std::{
    borrow::Cow,
    ffi::OsStr,
    path::{Path, PathBuf},
    sync::{
        atomic::{AtomicBool, Ordering},
        Arc,
    },
    thread,
};

use globset::{Candidate, GlobBuilder, GlobMatcher};
use once_cell::sync::Lazy;

use crate::error::Result;
use builtin::BUILTIN_MAPPINGS;
use ignored_suffixes::IgnoredSuffixes;

mod builtin;
pub mod ignored_suffixes;

/// Whether a glob pattern should be matched case-sensitively or case-insensitively.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Case {
    Sensitive,
    Insensitive,
}

/// On Windows, `PathAbs` and `fs::canonicalize` return verbatim paths (`\\?\C:\dir\file`,
/// `\\?\UNC\server\share\file`), which a pattern such as `C:/dir/*` would not match.
fn without_verbatim_prefix(path: &Path) -> Option<PathBuf> {
    if !cfg!(windows) {
        return None;
    }
    let path = path.to_str()?;
    match path.strip_prefix(r"\\?\UNC\") {
        Some(rest) => Some(format!(r"\\{rest}").into()),
        None => path.strip_prefix(r"\\?\").map(PathBuf::from),
    }
}

fn path_to_normalized_bytes(path: &OsStr) -> Option<Cow<'_, [u8]>> {
    #[cfg(unix)]
    {
        use std::os::unix::ffi::OsStrExt;
        Some(Cow::Borrowed(path.as_bytes()))
    }
    #[cfg(not(unix))]
    {
        let s = path.to_str()?;
        let bytes = s.as_bytes();
        if bytes.contains(&b'\\') {
            let mut normalized = bytes.to_vec();
            for b in &mut normalized {
                if *b == b'\\' {
                    *b = b'/';
                }
            }
            Some(Cow::Owned(normalized))
        } else {
            Some(Cow::Borrowed(bytes))
        }
    }
}

fn make_glob_matcher(from: &str, case: Case) -> Result<GlobMatcher> {
    let matcher = GlobBuilder::new(from)
        .case_insensitive(matches!(case, Case::Insensitive))
        .literal_separator(true)
        .build()?
        .compile_matcher();
    Ok(matcher)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum MappingTarget<'a> {
    /// For mapping a path to a specific syntax.
    MapTo(&'a str),

    /// For mapping a path (typically an extension-less file name) to an unknown
    /// syntax. This typically means later using the contents of the first line
    /// of the file to determine what syntax to use.
    MapToUnknown,

    /// For mapping a file extension (e.g. `*.conf`) to an unknown syntax. This
    /// typically means later using the contents of the first line of the file
    /// to determine what syntax to use. However, if a syntax handles a file
    /// name that happens to have the given file extension (e.g. `resolv.conf`),
    /// then that association will have higher precedence, and the mapping will
    /// be ignored.
    MapExtensionToUnknown,
}

#[derive(Debug, Clone, Default)]
pub struct SyntaxMapping<'a> {
    /// User-defined mappings at run time.
    ///
    /// Rules in front have precedence.
    custom_mappings: Vec<(GlobMatcher, MappingTarget<'a>)>,

    pub(crate) ignored_suffixes: IgnoredSuffixes<'a>,

    /// A flag to halt glob matcher building, which is offloaded to another thread.
    ///
    /// We have this so that we can signal the thread to halt early when appropriate.
    halt_glob_build: Arc<AtomicBool>,
}

impl Drop for SyntaxMapping<'_> {
    fn drop(&mut self) {
        // signal the offload thread to halt early
        self.halt_glob_build.store(true, Ordering::Relaxed);
    }
}

impl<'a> SyntaxMapping<'a> {
    pub fn new() -> SyntaxMapping<'a> {
        Default::default()
    }

    /// Start a thread to build the glob matchers for all builtin mappings.
    ///
    /// The use of this function while not necessary, is useful to speed up startup
    /// times by starting this work early in parallel.
    ///
    /// The thread halts if/when `halt_glob_build` is set to true.
    pub fn start_offload_build_all(&self) {
        let halt = Arc::clone(&self.halt_glob_build);
        thread::spawn(move || {
            for entry in BUILTIN_MAPPINGS.iter() {
                if halt.load(Ordering::Relaxed) {
                    break;
                }
                Lazy::force(&entry.glob);
            }
        });
        // Note that this thread is not joined upon completion because there's
        // no shared resources that need synchronization to be safely dropped.
        // If we later add code into this thread that requires interesting
        // resources (e.g. IO), it would be a good idea to store the handle
        // and join it on drop.
    }

    pub fn insert(&mut self, from: &str, to: MappingTarget<'a>) -> Result<()> {
        let matcher = make_glob_matcher(from, Case::Insensitive)?;
        self.custom_mappings.push((matcher, to));
        Ok(())
    }

    /// Like [`Self::insert`], but the glob pattern is matched case-sensitively.
    pub fn insert_case_sensitive(&mut self, from: &str, to: MappingTarget<'a>) -> Result<()> {
        let matcher = make_glob_matcher(from, Case::Sensitive)?;
        self.custom_mappings.push((matcher, to));
        Ok(())
    }

    /// Returns an iterator over all mappings. User-defined mappings are listed
    /// before builtin mappings; mappings in front have higher precedence.
    ///
    /// Builtin mappings' `GlobMatcher`s are lazily compiled.
    ///
    /// Note that this function only returns mappings that are valid under the
    /// current environment. For details see [`Self::builtin_mappings`].
    pub fn all_mappings(&self) -> impl Iterator<Item = (&GlobMatcher, &MappingTarget<'a>)> {
        self.custom_mappings()
            .iter()
            .map(|(matcher, target)| (matcher, target)) // as_ref
            .chain(
                // we need a map with a closure to "do" the lifetime variance
                // see: https://discord.com/channels/273534239310479360/1120124565591425034/1170543402870382653
                // also, clippy false positive:
                // see: https://github.com/rust-lang/rust-clippy/issues/9280
                #[allow(clippy::map_identity)]
                self.builtin_mappings().map(|rule| rule),
            )
    }

    /// Returns an iterator over all valid builtin mappings. Mappings in front
    /// have higher precedence.
    ///
    /// The `GlabMatcher`s are lazily compiled.
    ///
    /// Mappings that are invalid under the current environment (i.e. rule
    /// requires environment variable(s) that is unset, or the joined string
    /// after variable(s) replacement is not a valid glob expression) are
    /// ignored.
    pub fn builtin_mappings(
        &self,
    ) -> impl Iterator<Item = (&'static GlobMatcher, &'static MappingTarget<'static>)> {
        BUILTIN_MAPPINGS
            .iter()
            .filter_map(|entry| entry.glob.as_ref().map(|glob| (glob, &entry.target)))
    }

    /// Returns an iterator over all mapping glob pattern strings and targets
    /// without forcing regex compilation for static builtin rules.
    #[doc(hidden)]
    pub fn all_mapping_patterns(&self) -> impl Iterator<Item = (&str, &MappingTarget<'a>)> {
        self.custom_mappings()
            .iter()
            .map(|(matcher, target)| (matcher.glob().glob(), target))
            .chain(BUILTIN_MAPPINGS.iter().filter_map(|entry| {
                let pattern = match entry.pattern {
                    Some(pattern) => pattern,
                    None => entry.glob.as_ref()?.glob().glob(),
                };
                Some((pattern, &entry.target))
            }))
    }

    /// Returns all user-defined mappings.
    pub fn custom_mappings(&self) -> &[(GlobMatcher, MappingTarget<'a>)] {
        &self.custom_mappings
    }

    pub fn get_syntax_for(&self, path: impl AsRef<Path>) -> Option<MappingTarget<'a>> {
        struct LazyGlobCandidates<'p> {
            path: &'p Path,
            simplified_path: Option<&'p Path>,
            file_name: Option<&'p OsStr>,
            built: Option<(Candidate<'p>, Option<Candidate<'p>>, Option<Candidate<'p>>)>,
        }

        impl<'p> LazyGlobCandidates<'p> {
            fn is_match(&mut self, glob: &GlobMatcher) -> bool {
                let (candidate, candidate_simplified, candidate_filename) =
                    self.built.get_or_insert_with(|| {
                        (
                            Candidate::new(self.path),
                            self.simplified_path.map(Candidate::new),
                            self.file_name.map(Candidate::new),
                        )
                    });
                glob.is_match_candidate(candidate)
                    || candidate_simplified
                        .as_ref()
                        .is_some_and(|simplified| glob.is_match_candidate(simplified))
                    || candidate_filename
                        .as_ref()
                        .is_some_and(|filename| glob.is_match_candidate(filename))
            }
        }

        let path = path.as_ref();
        let simplified_path = without_verbatim_prefix(path);
        let file_name = path.file_name();
        let mut glob_candidates = LazyGlobCandidates {
            path,
            simplified_path: simplified_path.as_deref(),
            file_name,
            built: None,
        };

        // User-defined mappings always take precedence over builtins.
        for (glob, syntax) in self.custom_mappings() {
            if glob_candidates.is_match(glob) {
                return Some(*syntax);
            }
        }

        // Strip an ignored suffix before consulting builtin mappings, so a
        // builtin rule matching the suffix (e.g. `*.conf` or `*.h`) cannot
        // shadow the stripped file name. A stripped result is final: the
        // ignored suffix must not be resurrected through a builtin rule.
        if let Some(stripped_file_name) = file_name
            .and_then(OsStr::to_str)
            .and_then(|name| self.ignored_suffixes.strip_suffix(name))
        {
            let stripped_file_name = OsStr::new(stripped_file_name);
            if Path::new(stripped_file_name).file_name().is_none() {
                return self.get_syntax_for(stripped_file_name);
            }
            return self.get_syntax_for(path.with_file_name(stripped_file_name));
        }

        // Fast-path builtin matching: evaluate exact names, extensions, and
        // literal paths directly, and prefilter complex globs before compiling
        // regex-backed `GlobMatcher`s.
        let path_bytes = path_to_normalized_bytes(path.as_os_str());
        let simplified_bytes = simplified_path
            .as_deref()
            .map(|p| path_to_normalized_bytes(p.as_os_str()));
        let filename_bytes = file_name.map(path_to_normalized_bytes);

        let can_use_fast_path = path_bytes.is_some()
            && simplified_bytes.as_ref().is_none_or(Option::is_some)
            && filename_bytes.as_ref().is_none_or(Option::is_some);

        if can_use_fast_path {
            let mut fast_candidates: [&[u8]; 3] = [&[]; 3];
            let mut count = 0;
            if let Some(Some(ref fb)) = filename_bytes {
                fast_candidates[count] = fb.as_ref();
                count += 1;
            }
            if let Some(ref pb) = path_bytes {
                fast_candidates[count] = pb.as_ref();
                count += 1;
            }
            if let Some(Some(ref sb)) = simplified_bytes {
                fast_candidates[count] = sb.as_ref();
                count += 1;
            }
            let candidates_slice = &fast_candidates[..count];

            for entry in BUILTIN_MAPPINGS.iter() {
                match entry.fast.quick_match(candidates_slice) {
                    Some(true) => return Some(entry.target),
                    Some(false) => continue,
                    None => {
                        if let Some(glob) = entry.glob.as_ref() {
                            if glob_candidates.is_match(glob) {
                                return Some(entry.target);
                            }
                        }
                    }
                }
            }
        } else {
            for (glob, syntax) in self.builtin_mappings() {
                if glob_candidates.is_match(glob) {
                    return Some(*syntax);
                }
            }
        }

        None
    }

    pub fn insert_ignored_suffix(&mut self, suffix: &'a str) {
        self.ignored_suffixes.add_suffix(suffix);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn builtin_mappings_work() {
        let map = SyntaxMapping::new();

        assert_eq!(
            map.get_syntax_for("/path/to/build"),
            Some(MappingTarget::MapToUnknown)
        );
    }

    #[test]
    fn builtin_mappings_map_clang_tooling_config_to_yaml() {
        let map = SyntaxMapping::new();

        // clang-tidy uses the same YAML configuration format as clang-format
        for path in ["/path/to/.clang-format", "/path/to/.clang-tidy"] {
            assert_eq!(
                map.get_syntax_for(path),
                Some(MappingTarget::MapTo("YAML")),
                "{path} should map to YAML"
            );
        }
    }

    #[test]
    fn builtin_mappings_map_extensionless_linter_configs_to_yaml() {
        let map = SyntaxMapping::new();

        // none of these carry an extension, and each one is read as YAML by
        // the tool that owns it
        for path in [
            "/path/to/.yamllint",
            "/home/user/.config/yamllint/config",
            "/path/to/.prettierrc",
            "/path/to/.eslintrc",
        ] {
            assert_eq!(
                map.get_syntax_for(path),
                Some(MappingTarget::MapTo("YAML")),
                "{path} should map to YAML"
            );
        }
    }

    #[test]
    fn builtin_mappings_map_json_lockfiles_to_json() {
        let map = SyntaxMapping::new();

        // Composer and Deno write their lockfiles as plain JSON under a .lock name
        for path in ["/path/to/composer.lock", "/path/to/deno.lock"] {
            assert_eq!(
                map.get_syntax_for(path),
                Some(MappingTarget::MapTo("JSON")),
                "{path} should map to JSON"
            );
        }
    }

    #[test]
    fn builtin_mappings_map_msbuild_projects_to_xml() {
        let map = SyntaxMapping::new();

        for path in [
            "/path/to/app.fsproj",
            "/path/to/app.vcxproj",
            "/path/to/app.vcxproj.filters",
        ] {
            assert_eq!(
                map.get_syntax_for(path),
                Some(MappingTarget::MapTo("XML")),
                "{path} should map to XML"
            );
        }
        assert_eq!(map.get_syntax_for("/path/to/app.filters"), None);
        assert_eq!(map.get_syntax_for("/path/to/app.vcxproj.other"), None);
    }

    #[test]
    fn builtin_mappings_map_lazarus_programs_to_pascal() {
        let map = SyntaxMapping::new();

        assert_eq!(
            map.get_syntax_for("/path/to/project1.lpr"),
            Some(MappingTarget::MapTo("Pascal"))
        );
        // `*.pp` is also used for Free Pascal units, but it belongs to Puppet
        assert_eq!(map.get_syntax_for("/path/to/manifest.pp"), None);
    }

    #[cfg(unix)]
    #[test]
    fn builtin_mapping_for_grub_defaults() {
        let map = SyntaxMapping::new();

        assert_eq!(
            map.get_syntax_for("/etc/default/grub"),
            Some(MappingTarget::MapTo("Bourne Again Shell (bash)"))
        );
        assert_eq!(map.get_syntax_for("/etc/default/GRUB"), None);
        assert_eq!(map.get_syntax_for("/some/prefix/etc/default/grub"), None);
        assert_eq!(map.get_syntax_for("/tmp/grub"), None);
    }

    #[cfg(windows)]
    #[test]
    fn builtin_mapping_for_openssh_administrators_authorized_keys() {
        let map = SyntaxMapping::new();

        for path in [
            r"C:\ProgramData\ssh\administrators_authorized_keys",
            r"c:\programdata\SSH\Administrators_Authorized_Keys",
            r"\\?\C:\ProgramData\ssh\administrators_authorized_keys",
        ] {
            assert_eq!(
                map.get_syntax_for(path),
                Some(MappingTarget::MapTo("Authorized Keys")),
                "{path}"
            );
        }
        assert_eq!(
            map.get_syntax_for(r"D:\ProgramData\ssh\administrators_authorized_keys"),
            None
        );
        assert_eq!(
            map.get_syntax_for(r"C:\Users\me\administrators_authorized_keys"),
            None
        );
    }

    #[test]
    fn builtin_mappings_map_python_tool_configs_to_ini() {
        let map = SyntaxMapping::new();

        // each of these is read with Python's configparser
        for path in [
            "/path/to/.flake8",
            "/path/to/.bandit",
            "/path/to/.pydocstyle",
            "/path/to/.pydocstylerc",
            "/path/to/pylintrc",
            "/home/user/.config/pylintrc",
            "/etc/pylintrc",
            "/home/user/.pypirc",
            "/home/user/.config/pip/pip.conf",
            "/etc/pip.conf",
        ] {
            assert_eq!(
                map.get_syntax_for(path),
                Some(MappingTarget::MapTo("INI")),
                "{path} should map to INI"
            );
        }
    }

    #[test]
    fn builtin_mappings_map_dot_ignore_to_git_ignore() {
        let map = SyntaxMapping::new();

        // `.ignore` (ripgrep, fd) uses the .gitignore syntax, like the other
        // ignore dotfiles
        for path in [
            "/path/to/.ignore",
            "/path/to/.dockerignore",
            "/path/to/.rgignore",
        ] {
            assert_eq!(
                map.get_syntax_for(path),
                Some(MappingTarget::MapTo("Git Ignore")),
                "{path} should map to Git Ignore"
            );
        }
    }

    #[test]
    fn all_mapping_patterns_matches_all_mappings() {
        let mut map = SyntaxMapping::new();
        map.insert("*.myext", MappingTarget::MapTo("Rust")).unwrap();
        let via_patterns: Vec<(&str, MappingTarget<'_>)> = map
            .all_mapping_patterns()
            .map(|(pat, target)| (pat, *target))
            .collect();
        let via_matchers: Vec<(&str, MappingTarget<'_>)> = map
            .all_mappings()
            .map(|(matcher, target)| (matcher.glob().glob(), *target))
            .collect();
        assert_eq!(via_patterns, via_matchers);
    }

    #[test]
    fn all_fixed_builtin_mappings_can_compile() {
        let map = SyntaxMapping::new();

        // collect call evaluates all lazy closures
        // fixed builtin mappings will panic if they fail to compile
        let _mappings = map.builtin_mappings().collect::<Vec<_>>();
    }

    #[test]
    fn builtin_mappings_matcher_only_compile_once() {
        let map = SyntaxMapping::new();

        let two_iterations: Vec<_> = (0..2)
            .map(|_| {
                // addresses of every matcher
                map.builtin_mappings()
                    .map(|(matcher, _)| matcher as *const _ as usize)
                    .collect::<Vec<_>>()
            })
            .collect();

        // if the matchers are only compiled once, their address should remain the same
        assert_eq!(two_iterations[0], two_iterations[1]);
    }

    #[test]
    fn custom_mappings_work() {
        let mut map = SyntaxMapping::new();
        map.insert("/path/to/Cargo.lock", MappingTarget::MapTo("TOML"))
            .ok();
        map.insert("/path/to/.ignore", MappingTarget::MapTo("Git Ignore"))
            .ok();

        assert_eq!(
            map.get_syntax_for("/path/to/Cargo.lock"),
            Some(MappingTarget::MapTo("TOML"))
        );
        assert_eq!(map.get_syntax_for("/path/to/other.lock"), None);

        assert_eq!(
            map.get_syntax_for("/path/to/.ignore"),
            Some(MappingTarget::MapTo("Git Ignore"))
        );
    }

    #[cfg(windows)]
    #[test]
    fn custom_mappings_match_verbatim_paths() {
        let mut map = SyntaxMapping::new();
        map.insert("C:/dir/*.myconf", MappingTarget::MapTo("INI"))
            .unwrap();
        map.insert(r"\\server\share\*.myconf", MappingTarget::MapTo("TOML"))
            .unwrap();
        map.insert(r"\\?\C:\literal\*.myconf", MappingTarget::MapTo("JSON"))
            .unwrap();

        for (path, expected) in [
            (r"C:\dir\file.myconf", Some(MappingTarget::MapTo("INI"))),
            (r"\\?\C:\dir\file.myconf", Some(MappingTarget::MapTo("INI"))),
            (r"\\?\D:\dir\file.myconf", None),
            (
                r"\\?\C:\literal\file.myconf",
                Some(MappingTarget::MapTo("JSON")),
            ),
            (
                r"\\?\UNC\server\share\file.myconf",
                Some(MappingTarget::MapTo("TOML")),
            ),
        ] {
            assert_eq!(map.get_syntax_for(path), expected, "{path}");
        }
    }

    #[test]
    fn custom_mappings_with_ignored_suffix_preserve_paths() {
        for (pattern, parent) in [
            ("/path/to/file.demo", "/path/to"),
            ("/path/to/*.demo", "/path/to"),
            ("path/to/*.demo", "path/to"),
        ] {
            let mut map = SyntaxMapping::new();
            map.insert(pattern, MappingTarget::MapTo("JSON")).unwrap();
            map.insert_ignored_suffix(".custom");

            for suffix in ["", ".bak", ".bak.old", ".custom.custom"] {
                let path = Path::new(parent).join(format!("file.demo{suffix}"));
                assert_eq!(
                    map.get_syntax_for(&path),
                    Some(MappingTarget::MapTo("JSON")),
                    "{pattern}: {}",
                    path.display()
                );
            }
            assert_eq!(map.get_syntax_for("/path/elsewhere/file.demo.bak"), None);
        }
    }

    #[test]
    fn custom_mappings_with_ignored_suffix_preserve_precedence() {
        for (first, second) in [("/path/to/*.demo", "*.demo"), ("*.demo", "/path/to/*.demo")] {
            let mut map = SyntaxMapping::new();
            map.insert(first, MappingTarget::MapTo("first")).unwrap();
            map.insert(second, MappingTarget::MapTo("second")).unwrap();
            assert_eq!(
                map.get_syntax_for("/path/to/file.demo.bak"),
                Some(MappingTarget::MapTo("first"))
            );

            map.insert("*.bak", MappingTarget::MapTo("backup")).unwrap();
            assert_eq!(
                map.get_syntax_for("/path/to/file.demo.bak"),
                Some(MappingTarget::MapTo("backup"))
            );
        }
    }

    #[test]
    fn ignored_suffix_is_stripped_before_builtin_mappings() {
        for (suffix, path) in [
            (".conf", "/path/to/data.json.conf"),
            (".h", "/path/to/data.json.h"),
        ] {
            let mut map = SyntaxMapping::new();
            map.insert_ignored_suffix(suffix);
            assert_eq!(map.get_syntax_for(path), None, "{path}");
        }

        let mut map = SyntaxMapping::new();
        map.insert_ignored_suffix(".custom");
        assert_eq!(
            map.get_syntax_for("/path/to/httpd.conf.custom"),
            Some(MappingTarget::MapTo("Apache Conf"))
        );
    }

    #[test]
    fn custom_mappings_with_empty_stripped_filename() {
        let mut map = SyntaxMapping::new();
        map.insert("to", MappingTarget::MapTo("parent")).unwrap();
        map.insert_ignored_suffix(".custom");

        for name in [
            "~", ".bak", ".custom", "~.bak", ".~", "..bak", "..custom", "...bak",
        ] {
            assert_eq!(map.get_syntax_for(Path::new("/path/to").join(name)), None);
        }

        map.insert("", MappingTarget::MapTo("empty")).unwrap();
        assert_eq!(
            map.get_syntax_for("/path/to/~.bak"),
            Some(MappingTarget::MapTo("empty"))
        );

        for (pattern, name) in [(".", ".~"), (".", "..bak"), ("..", "...bak")] {
            let mut map = SyntaxMapping::new();
            map.insert(pattern, MappingTarget::MapTo("dot")).unwrap();
            assert_eq!(
                map.get_syntax_for(Path::new("/path/to").join(name)),
                Some(MappingTarget::MapTo("dot"))
            );
        }
    }

    #[test]
    fn custom_mappings_override_builtin() {
        let mut map = SyntaxMapping::new();

        assert_eq!(
            map.get_syntax_for("/path/to/httpd.conf"),
            Some(MappingTarget::MapTo("Apache Conf"))
        );
        map.insert("httpd.conf", MappingTarget::MapTo("My Syntax"))
            .ok();
        assert_eq!(
            map.get_syntax_for("/path/to/httpd.conf"),
            Some(MappingTarget::MapTo("My Syntax"))
        );
    }

    #[test]
    fn custom_mappings_precedence() {
        let mut map = SyntaxMapping::new();

        map.insert("/path/to/foo", MappingTarget::MapTo("alpha"))
            .ok();
        map.insert("/path/to/foo", MappingTarget::MapTo("bravo"))
            .ok();
        assert_eq!(
            map.get_syntax_for("/path/to/foo"),
            Some(MappingTarget::MapTo("alpha"))
        );
    }

    #[test]
    fn case_sensitive_custom_mappings_work() {
        let mut map = SyntaxMapping::new();
        map.insert_case_sensitive("MY_SPECIAL_FILE", MappingTarget::MapTo("Python"))
            .ok();

        // Exact case matches
        assert_eq!(
            map.get_syntax_for("/path/to/MY_SPECIAL_FILE"),
            Some(MappingTarget::MapTo("Python"))
        );
        // Different case should NOT match the case-sensitive rule
        assert_eq!(map.get_syntax_for("/path/to/my_special_file"), None);
        assert_eq!(map.get_syntax_for("/path/to/My_Special_File"), None);
    }

    #[test]
    fn builtin_mappings_build_is_case_sensitive() {
        let map = SyntaxMapping::new();

        // "BUILD" (uppercase) should map to Python via case-sensitive builtin
        assert_eq!(
            map.get_syntax_for("/path/to/BUILD"),
            Some(MappingTarget::MapTo("Python"))
        );
        // "build" (lowercase) should still map to MapToUnknown
        assert_eq!(
            map.get_syntax_for("/path/to/build"),
            Some(MappingTarget::MapToUnknown)
        );
        // Mixed case should NOT match the Python rule
        assert_eq!(
            map.get_syntax_for("/path/to/Build"),
            Some(MappingTarget::MapToUnknown)
        );
    }

    #[test]
    fn fast_builtin_matcher_matches_globset_exactly() {
        let map = SyntaxMapping::new();

        // Reference implementation: force and evaluate every builtin GlobMatcher.
        let globset_match = |path: &Path| -> Option<MappingTarget<'static>> {
            let candidate = Candidate::new(path);
            let simplified_path = without_verbatim_prefix(path);
            let candidate_simplified = simplified_path.as_ref().map(Candidate::new);
            let candidate_filename = path.file_name().map(Candidate::new);
            for (glob, target) in map.builtin_mappings() {
                if glob.is_match_candidate(&candidate)
                    || candidate_simplified
                        .as_ref()
                        .is_some_and(|simplified| glob.is_match_candidate(simplified))
                    || candidate_filename
                        .as_ref()
                        .is_some_and(|filename| glob.is_match_candidate(filename))
                {
                    return Some(*target);
                }
            }
            None
        };

        let sample_paths = [
            "",
            ".",
            "..",
            "/",
            "src/lib.rs",
            "/home/user/project/src/config.rs",
            "/path/to/BUILD",
            "/path/to/build",
            "/path/to/Build",
            "/path/to/httpd.conf",
            "/path/to/HTTPD.CONF",
            "/path/to/foo.conf",
            "/path/to/.conf",
            ".conf",
            "/path/to/foo.conf/",
            "/path/to/foo.h",
            "/path/to/foo.H",
            "/path/to/foo.jsonl",
            "/path/to/Containerfile",
            "/path/to/justfile",
            "/path/to/my.justfile",
            "/path/to/.gitignore",
            "/path/to/.dockerignore",
            "/path/to/.ignore",
            "/path/to/ignore",
            "/home/user/.aws/credentials",
            ".aws/credentials",
            "/home/user/.aws/config",
            "/home/user/.config/bat/config",
            "bat/config",
            "/home/user/.config/gcloud/configurations/config_default",
            "/home/user/.kube/config",
            "/home/user/.ssh/config",
            "/home/user/.ssh/conf.d/config",
            ".ssh/config",
            "/home/user/.sshconfig",
            "/home/user/.config/yamllint/config",
            "/etc/os-release",
            "/etc/OS-RELEASE",
            "/etc//os-release",
            "/usr/lib/os-release",
            "/usr/lib/extension-release.d/extension-release.foo",
            "/etc/dnf/dnf.conf",
            "/etc/yum.repos.d/fedora.repo",
            "/etc/kubernetes/admin.conf",
            "/etc/pacman.conf",
            "/etc/pacman.d/hooks/my.hook",
            "/usr/share/libalpm/hooks/my.hook",
            "/etc/containers/registries.conf",
            "/etc/containers/registries.conf.d/00-shortnames.conf",
            "/usr/share/containers/storage.conf",
            "/etc/containers/systemd/my.container",
            "/etc/containers/systemd/sub/my.volume",
            "/etc/containers/systemd/my.txt",
            "/etc/systemd/system/foo.service",
            "/etc/systemd/journald.conf",
            "/etc/systemd/sub/foo.example",
            "/etc/apache2/apache2.conf",
            "/etc/apache2/sites-enabled/000-default",
            "/etc/httpd/conf/httpd.conf",
            "/etc/letsencrypt/renewal/example.com.conf",
            "/etc/nginx/nginx.conf",
            "/etc/nginx/conf.d/default.conf",
            "/etc/nginx/sites-available/default",
            "/etc/wireguard/wg0.conf",
            "/var/mail/root",
            "/var/spool/mail/root",
            "/var/log/dmesg",
            "/etc/profile",
            "/home/user/.bashrc",
            "/home/user/bashrc",
            "/home/user/fish_history",
            "/home/user/.config/ghostty/themes/nord",
            "/home/user/.config/ghostty/sub/custom.ghostty",
            "/path/to/paru.conf",
            "/path/to/rails",
            "/path/to/bin/rails",
        ];

        for raw in sample_paths {
            let path = Path::new(raw);
            let expected = globset_match(path);
            let actual = map.get_syntax_for(path);
            assert_eq!(actual, expected, "mismatch for path: {raw:?}");
        }

        // Also check dynamic env-expanded paths when HOME / XDG_CONFIG_HOME are set.
        let mut dynamic_paths = Vec::new();
        if let Ok(home) = std::env::var("HOME") {
            dynamic_paths.push(PathBuf::from(&home).join(".config/git/config"));
            dynamic_paths.push(PathBuf::from(&home).join(".config/git/ignore"));
            dynamic_paths.push(PathBuf::from(&home).join(".config/git/attributes"));
            dynamic_paths.push(PathBuf::from(&home).join(".config/containers/storage.conf"));
        }
        if let Ok(xdg) = std::env::var("XDG_CONFIG_HOME") {
            dynamic_paths.push(PathBuf::from(&xdg).join("git/config"));
            dynamic_paths.push(PathBuf::from(&xdg).join("git/ignore"));
            dynamic_paths.push(PathBuf::from(&xdg).join("git/attributes"));
            dynamic_paths.push(PathBuf::from(&xdg).join("containers/storage.conf"));
        }
        for path in &dynamic_paths {
            assert_eq!(
                map.get_syntax_for(path),
                globset_match(path),
                "mismatch for dynamic path: {}",
                path.display()
            );
        }
    }

    #[test]
    fn fast_builtin_matcher_skips_unrelated_paths_without_glob_fallback() {
        let candidates: [&[u8]; 2] = [b"config.rs", b"/home/user/repo/src/config.rs"];
        for entry in BUILTIN_MAPPINGS.iter() {
            if let Some(matched) = entry.fast.quick_match(&candidates) {
                assert!(
                    !matched,
                    "unrelated Rust path should not match builtin rule"
                );
            } else {
                // Only rules with no static literal tokens (e.g. `${PARU_CONF}`)
                // may fall through to `entry.glob` for an unrelated `.rs` path.
                assert!(
                    matches!(
                        entry.fast,
                        builtin::FastMatcher::Prefilter {
                            required_sub: "",
                            required_suffix: "",
                            ..
                        }
                    ),
                    "unexpected prefilter fallthrough for src/config.rs"
                );
            }
        }
    }
}
