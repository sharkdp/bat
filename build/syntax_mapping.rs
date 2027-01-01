use std::{
    convert::Infallible,
    env, fs,
    path::{Path, PathBuf},
    str::FromStr,
};

use anyhow::{anyhow, bail};
use indexmap::IndexMap;
use itertools::Itertools;
use once_cell::sync::Lazy;
use proc_macro2::TokenStream;
use quote::{quote, ToTokens, TokenStreamExt};
use regex::Regex;
use serde_derive::Deserialize;
use serde_with::DeserializeFromStr;
use walkdir::WalkDir;

/// Known mapping targets.
///
/// Corresponds to `syntax_mapping::MappingTarget`.
#[allow(clippy::enum_variant_names)]
#[derive(Clone, Debug, Eq, PartialEq, Hash, DeserializeFromStr)]
pub enum MappingTarget {
    MapTo(String),
    MapToUnknown,
    MapExtensionToUnknown,
}
impl FromStr for MappingTarget {
    type Err = Infallible;
    fn from_str(s: &str) -> Result<Self, Self::Err> {
        match s {
            "MappingTarget::MapToUnknown" => Ok(Self::MapToUnknown),
            "MappingTarget::MapExtensionToUnknown" => Ok(Self::MapExtensionToUnknown),
            syntax => Ok(Self::MapTo(syntax.into())),
        }
    }
}
impl ToTokens for MappingTarget {
    fn to_tokens(&self, tokens: &mut TokenStream) {
        let t = match self {
            Self::MapTo(syntax) => quote! { MappingTarget::MapTo(#syntax) },
            Self::MapToUnknown => quote! { MappingTarget::MapToUnknown },
            Self::MapExtensionToUnknown => quote! { MappingTarget::MapExtensionToUnknown },
        };
        tokens.append_all(t);
    }
}

/// Helper type for deserializing a `Matcher` from either a plain string or a
/// `{ glob = "...", case_sensitive = true }` struct.
#[derive(Deserialize)]
#[serde(untagged)]
enum RawMatcher {
    Simple(String),
    Full {
        glob: String,
        case_sensitive: Option<bool>,
    },
}

/// Whether a glob pattern should be matched case-sensitively or case-insensitively.
///
/// Mirrors the runtime `Case` type in `src/syntax_mapping.rs`.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
enum Case {
    Sensitive,
    Insensitive,
}
impl ToTokens for Case {
    fn to_tokens(&self, tokens: &mut TokenStream) {
        let t = match self {
            Self::Sensitive => quote! { Case::Sensitive },
            Self::Insensitive => quote! { Case::Insensitive },
        };
        tokens.append_all(t);
    }
}

/// A single matcher.
///
/// Codegen converts this into a `Lazy<Option<GlobMatcher>>`.
#[derive(Clone, Debug, PartialEq, Eq, Hash, Deserialize)]
#[serde(try_from = "RawMatcher")]
struct Matcher {
    segments: Vec<MatcherSegment>,
    /// Whether the glob pattern should be matched case-sensitively.
    ///
    /// Defaults to `Case::Insensitive` for backwards compatibility.
    case: Case,
}
/// Parse the glob pattern of a matcher.
///
/// Note that this implementation is rather strict: it will greedily interpret
/// every valid environment variable replacement as such, then immediately
/// hard-error if it finds a '$' anywhere in the remaining text segments.
///
/// The reason for this strictness is I currently cannot think of a valid reason
/// why you would ever need '$' as plaintext in a glob pattern. Therefore any
/// such occurrences are likely human errors.
///
/// If we later discover some edge cases, it's okay to make it more permissive.
///
/// Revision history:
/// - 2024-02-20: allow `{` and `}` (glob brace expansion)
fn parse_glob(s: &str) -> Result<Vec<MatcherSegment>, anyhow::Error> {
    use MatcherSegment as Seg;
    static VAR_REGEX: Lazy<Regex> = Lazy::new(|| Regex::new(r"\$\{([\w\d_]+)\}").unwrap());

    let mut segments = vec![];
    let mut text_start = 0;
    for capture in VAR_REGEX.captures_iter(s) {
        let match_0 = capture.get(0).unwrap();

        // text before this var
        let text_end = match_0.start();
        segments.push(Seg::Text(s[text_start..text_end].into()));
        text_start = match_0.end();

        // this var
        segments.push(Seg::Env(capture.get(1).unwrap().as_str().into()));
    }
    // possible trailing text
    segments.push(Seg::Text(s[text_start..].into()));

    // cleanup empty text segments
    let non_empty_segments = segments
        .into_iter()
        .filter(|seg| seg.text().map(|t| !t.is_empty()).unwrap_or(true))
        .collect_vec();

    // sanity check
    if non_empty_segments
        .windows(2)
        .any(|segs| segs[0].is_text() && segs[1].is_text())
    {
        unreachable!("Parsed into consecutive text segments: {non_empty_segments:?}");
    }

    // guard empty case
    if non_empty_segments.is_empty() {
        bail!(r#"Parsed an empty matcher: "{s}""#);
    }

    // guard variable syntax leftover fragments
    if non_empty_segments
        .iter()
        .filter_map(Seg::text)
        .any(|t| t.contains('$'))
    {
        bail!(r#"Invalid matcher: "{s}""#);
    }

    Ok(non_empty_segments)
}
impl TryFrom<RawMatcher> for Matcher {
    type Error = anyhow::Error;
    fn try_from(raw: RawMatcher) -> Result<Self, Self::Error> {
        const DEFAULT_CASE: Case = Case::Insensitive;
        match &raw {
            RawMatcher::Simple(s) => {
                let segments = parse_glob(s)?;
                Ok(Self {
                    segments,
                    case: DEFAULT_CASE,
                })
            }
            RawMatcher::Full {
                glob,
                case_sensitive,
            } => {
                let segments = parse_glob(glob)?;
                let case = match case_sensitive {
                    None => DEFAULT_CASE,
                    Some(false) => Case::Insensitive,
                    Some(true) => Case::Sensitive,
                };
                Ok(Self { segments, case })
            }
        }
    }
}
impl ToTokens for Matcher {
    fn to_tokens(&self, tokens: &mut TokenStream) {
        let case = &self.case;
        let t = match self.segments.as_slice() {
            [] => unreachable!("0-length matcher should never be created"),
            [MatcherSegment::Text(text)] => {
                quote! { Lazy::new(|| Some(build_matcher_fixed(#text, #case))) }
            }
            // parser logic ensures that this case can only happen when there are dynamic segments
            segs @ [_, ..] => {
                quote! { Lazy::new(|| build_matcher_dynamic(&[ #(#segs),* ], #case)) }
            }
        };
        tokens.append_all(t);
    }
}

/// A segment in a matcher.
///
/// Corresponds to `syntax_mapping::MatcherSegment`.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
enum MatcherSegment {
    Text(String),
    Env(String),
}
impl ToTokens for MatcherSegment {
    fn to_tokens(&self, tokens: &mut TokenStream) {
        let t = match self {
            Self::Text(text) => quote! { MatcherSegment::Text(#text) },
            Self::Env(env) => quote! { MatcherSegment::Env(#env) },
        };
        tokens.append_all(t);
    }
}
#[allow(dead_code)]
impl MatcherSegment {
    fn is_text(&self) -> bool {
        matches!(self, Self::Text(_))
    }
    fn is_env(&self) -> bool {
        matches!(self, Self::Env(_))
    }
    fn text(&self) -> Option<&str> {
        match self {
            Self::Text(t) => Some(t),
            Self::Env(_) => None,
        }
    }
    fn env(&self) -> Option<&str> {
        match self {
            Self::Text(_) => None,
            Self::Env(t) => Some(t),
        }
    }
}

/// A struct that models a single .toml file in /src/syntax_mapping/builtins/.
#[derive(Clone, Debug, Deserialize)]
struct MappingDefModel {
    #[serde(default)]
    mappings: IndexMap<MappingTarget, Vec<Matcher>>,
}
impl MappingDefModel {
    fn into_mapping_list(self) -> MappingList {
        let list = self
            .mappings
            .into_iter()
            .flat_map(|(target, matchers)| {
                matchers
                    .into_iter()
                    .map(|matcher| (matcher, target.clone()))
                    .collect::<Vec<_>>()
            })
            .collect();
        MappingList(list)
    }
}

/// Compile-time classification of a builtin matcher so runtime matching can
/// evaluate exact names, extensions, and literal paths directly or reject
/// non-matching paths before compiling a regex-backed `GlobMatcher`.
#[derive(Clone, Debug)]
enum FastMatcher {
    Exact(String, Case),
    Extension(String, Case),
    LiteralPath(String, Case),
    Prefilter {
        required_sub: String,
        required_suffix: String,
        case: Case,
    },
}

impl ToTokens for FastMatcher {
    fn to_tokens(&self, tokens: &mut TokenStream) {
        let t = match self {
            Self::Exact(lit, case) => quote! { FastMatcher::Exact(#lit, #case) },
            Self::Extension(ext, case) => quote! { FastMatcher::Extension(#ext, #case) },
            Self::LiteralPath(path, case) => quote! { FastMatcher::LiteralPath(#path, #case) },
            Self::Prefilter {
                required_sub,
                required_suffix,
                case,
            } => quote! {
                FastMatcher::Prefilter {
                    required_sub: #required_sub,
                    required_suffix: #required_suffix,
                    case: #case,
                }
            },
        };
        tokens.append_all(t);
    }
}

fn is_glob_meta(c: char) -> bool {
    matches!(c, '*' | '?' | '[' | ']' | '{' | '}' | '\\')
}

impl Matcher {
    fn fast_matcher(&self) -> FastMatcher {
        if let [MatcherSegment::Text(text)] = self.segments.as_slice() {
            if text.is_ascii() {
                if !text.chars().any(is_glob_meta) {
                    return if text.contains('/') {
                        FastMatcher::LiteralPath(text.clone(), self.case.clone())
                    } else {
                        FastMatcher::Exact(text.clone(), self.case.clone())
                    };
                }
                if let Some(ext) = text.strip_prefix('*') {
                    if ext.starts_with('.')
                        && ext.len() > 1
                        && !ext.contains('/')
                        && !ext.chars().any(is_glob_meta)
                    {
                        return FastMatcher::Extension(ext.to_owned(), self.case.clone());
                    }
                }
            }
        }

        // Conservatively extract required ASCII literal runs outside brace/class
        // expressions to prefilter paths before compiling `GlobMatcher`.
        let mut runs: Vec<(String, bool)> = Vec::new();
        let mut saw_env = false;

        let push_run = |runs: &mut Vec<(String, bool)>,
                        mut slice: &str,
                        strip_leading_slash: bool,
                        strip_trailing_slash: bool,
                        is_final: bool| {
            if strip_leading_slash {
                slice = slice.trim_start_matches('/');
            }
            if strip_trailing_slash {
                slice = slice.trim_end_matches('/');
            }
            if !slice.is_empty() {
                runs.push((slice.to_owned(), is_final));
            }
        };

        for (seg_idx, seg) in self.segments.iter().enumerate() {
            match seg {
                MatcherSegment::Env(_) => {
                    saw_env = true;
                }
                MatcherSegment::Text(text) => {
                    let bytes = text.as_bytes();
                    // Skip non-ASCII text or character classes conservatively.
                    if !text.is_ascii() || bytes.contains(&b'[') || bytes.contains(&b']') {
                        continue;
                    }
                    let mut i = 0;
                    let mut after_env = seg_idx > 0 && self.segments[seg_idx - 1].is_env();
                    if saw_env {
                        // A preceding env var could contain `{`, so ignore text up to any `}`.
                        if let Some(pos) = bytes.iter().rposition(|&b| b == b'}') {
                            i = pos + 1;
                            after_env = false;
                        }
                    }

                    let mut brace_depth: usize = 0;
                    let mut after_globstar = false;
                    let mut run_start: Option<usize> = None;
                    let mut run_after_boundary = after_env;

                    while i < bytes.len() {
                        let b = bytes[i];
                        if b == b'\\' {
                            if let Some(rs) = run_start.take() {
                                push_run(&mut runs, &text[rs..i], run_after_boundary, false, false);
                            }
                            after_globstar = false;
                            after_env = false;
                            i += 2;
                            continue;
                        }
                        if b == b'{' {
                            if let Some(rs) = run_start.take() {
                                push_run(&mut runs, &text[rs..i], run_after_boundary, false, false);
                            }
                            brace_depth += 1;
                            after_globstar = false;
                            after_env = false;
                            i += 1;
                            continue;
                        }
                        if b == b'}' {
                            if let Some(rs) = run_start.take() {
                                push_run(&mut runs, &text[rs..i], run_after_boundary, false, false);
                            }
                            brace_depth = brace_depth.saturating_sub(1);
                            after_globstar = false;
                            after_env = false;
                            i += 1;
                            continue;
                        }
                        if brace_depth > 0 {
                            i += 1;
                            continue;
                        }
                        if b == b'*' || b == b'?' {
                            let is_globstar =
                                b == b'*' && i + 1 < bytes.len() && bytes[i + 1] == b'*';
                            if let Some(rs) = run_start.take() {
                                push_run(
                                    &mut runs,
                                    &text[rs..i],
                                    run_after_boundary,
                                    is_globstar,
                                    false,
                                );
                            }
                            after_env = false;
                            if is_globstar {
                                after_globstar = true;
                                while i < bytes.len() && bytes[i] == b'*' {
                                    i += 1;
                                }
                            } else {
                                after_globstar = false;
                                i += 1;
                            }
                            continue;
                        }
                        if run_start.is_none() {
                            run_start = Some(i);
                            run_after_boundary = after_globstar || after_env;
                            after_globstar = false;
                            after_env = false;
                        }
                        i += 1;
                    }

                    if let Some(rs) = run_start.take() {
                        let is_final = seg_idx + 1 == self.segments.len();
                        let before_env = seg_idx + 1 < self.segments.len()
                            && self.segments[seg_idx + 1].is_env();
                        push_run(
                            &mut runs,
                            &text[rs..],
                            run_after_boundary,
                            before_env,
                            is_final,
                        );
                    }
                }
            }
        }

        let required_suffix = runs
            .iter()
            .find(|(_, is_final)| *is_final)
            .map(|(s, _)| s.clone())
            .unwrap_or_default();
        let required_sub = runs
            .iter()
            .filter(|(s, _)| required_suffix.is_empty() || !required_suffix.ends_with(s.as_str()))
            .max_by_key(|(s, _)| s.len())
            .map(|(s, _)| s.clone())
            .unwrap_or_default();

        FastMatcher::Prefilter {
            required_sub,
            required_suffix,
            case: self.case.clone(),
        }
    }
}

#[derive(Clone, Debug)]
struct MappingList(Vec<(Matcher, MappingTarget)>);
impl ToTokens for MappingList {
    fn to_tokens(&self, tokens: &mut TokenStream) {
        let len = self.0.len();
        let array_items = self.0.iter().map(|(matcher, target)| {
            let fast = matcher.fast_matcher();
            let pattern = match matcher.segments.as_slice() {
                [MatcherSegment::Text(text)] => quote! { Some(#text) },
                _ => quote! { None },
            };
            quote! {
                BuiltinMapping {
                    pattern: #pattern,
                    fast: #fast,
                    glob: #matcher,
                    target: #target,
                }
            }
        });

        let t = quote! {
            /// Generated by build script from /src/syntax_mapping/builtins/.
            pub(crate) static BUILTIN_MAPPINGS: [BuiltinMapping; #len] = [#(#array_items),*];
        };
        tokens.append_all(t);
    }
}

/// Get the list of paths to all mapping definition files that should be
/// included for the current target platform.
fn get_def_paths() -> anyhow::Result<Vec<PathBuf>> {
    let source_subdirs = [
        "common",
        #[cfg(target_family = "unix")]
        "unix-family",
        #[cfg(any(
            target_os = "freebsd",
            target_os = "netbsd",
            target_os = "openbsd",
            target_os = "macos"
        ))]
        "bsd-family",
        #[cfg(target_os = "linux")]
        "linux",
        #[cfg(target_os = "macos")]
        "macos",
        #[cfg(target_os = "windows")]
        "windows",
    ];

    let mut toml_paths = vec![];
    for subdir_name in source_subdirs {
        let subdir = Path::new("src/syntax_mapping/builtins").join(subdir_name);
        if !subdir.try_exists()? {
            // Directory might not exist due to this `cargo vendor` bug:
            // https://github.com/rust-lang/cargo/issues/15080
            continue;
        }
        let wd = WalkDir::new(subdir);
        let paths = wd
            .into_iter()
            .filter_map_ok(|entry| {
                let path = entry.path();
                (path.is_file() && path.extension().map(|ext| ext == "toml").unwrap_or(false))
                    .then(|| path.to_owned())
            })
            .collect::<Result<Vec<_>, _>>()?;
        toml_paths.extend(paths);
    }

    toml_paths.sort_by_key(|path| {
        path.file_name()
            .expect("file name should not terminate in ..")
            .to_owned()
    });

    Ok(toml_paths)
}

fn read_all_mappings() -> anyhow::Result<MappingList> {
    let mut all_mappings = vec![];

    for path in get_def_paths()? {
        let toml_string = fs::read_to_string(path)?;
        let mappings = toml::from_str::<MappingDefModel>(&toml_string)?.into_mapping_list();
        all_mappings.extend(mappings.0);
    }

    let duplicates = all_mappings
        .iter()
        .duplicates_by(|(matcher, _)| matcher)
        .collect_vec();
    if !duplicates.is_empty() {
        bail!("Rules with duplicate matchers found: {duplicates:?}");
    }

    Ok(MappingList(all_mappings))
}

/// Build the static syntax mappings defined in /src/syntax_mapping/builtins/
/// into a .rs source file, which is to be inserted with `include!`.
pub fn build_static_mappings() -> anyhow::Result<()> {
    println!("cargo:rerun-if-changed=src/syntax_mapping/builtins/");

    let mappings = read_all_mappings()?;

    // IMPRV: parse + unparse is a bit cringe, but there seems to be no better
    // option given the limited APIs of `prettyplease`
    let rs_src = syn::parse_file(&mappings.to_token_stream().to_string())?;
    let rs_src_pretty = prettyplease::unparse(&rs_src);

    let codegen_path = Path::new(&env::var_os("OUT_DIR").ok_or(anyhow!("OUT_DIR is unset"))?)
        .join("codegen_static_syntax_mappings.rs");

    fs::write(codegen_path, rs_src_pretty)?;

    Ok(())
}
