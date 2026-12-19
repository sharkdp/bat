use std::env;

use globset::GlobMatcher;
use once_cell::sync::Lazy;

use crate::syntax_mapping::{make_glob_matcher, Case, MappingTarget};

/// A builtin syntax mapping rule paired with a fast compile-time matcher or
/// prefilter so common paths avoid compiling regex-backed `GlobMatcher`s.
pub(crate) struct BuiltinMapping {
    pub(crate) pattern: Option<&'static str>,
    pub(crate) fast: FastMatcher,
    pub(crate) glob: Lazy<Option<GlobMatcher>>,
    pub(crate) target: MappingTarget<'static>,
}

/// Fast-path matcher / prefilter generated at build time for builtin rules.
///
/// All string slices stored here are guaranteed to be pure ASCII, matching
/// `globset`'s `(?-u)` ASCII-only case folding semantics.
pub(crate) enum FastMatcher {
    Exact(&'static str, Case),
    Extension(&'static str, Case),
    // The builtin mappings with a literal path are all unix-only ones such as /etc/...
    #[cfg_attr(not(unix), allow(dead_code))]
    LiteralPath(&'static str, Case),
    Prefilter {
        required_sub: &'static str,
        required_suffix: &'static str,
        case: Case,
    },
}

#[inline]
fn eq_bytes(candidate: &[u8], pattern: &[u8], case: Case) -> bool {
    match case {
        Case::Sensitive => candidate == pattern,
        Case::Insensitive => candidate.eq_ignore_ascii_case(pattern),
    }
}

#[inline]
fn ends_with_bytes(candidate: &[u8], suffix: &[u8], case: Case) -> bool {
    let Some(tail) = candidate
        .len()
        .checked_sub(suffix.len())
        .map(|start| &candidate[start..])
    else {
        return false;
    };
    eq_bytes(tail, suffix, case)
}

#[inline]
fn contains_bytes(candidate: &[u8], needle: &[u8], case: Case) -> bool {
    if needle.is_empty() {
        return true;
    }
    match case {
        Case::Sensitive => candidate.windows(needle.len()).any(|w| w == needle),
        Case::Insensitive => candidate
            .windows(needle.len())
            .any(|w| w.eq_ignore_ascii_case(needle)),
    }
}

impl FastMatcher {
    /// Returns `Some(true)` on a definitive match, `Some(false)` when no
    /// candidate can possibly match, or `None` when the full `GlobMatcher`
    /// must be evaluated.
    #[inline]
    pub(crate) fn quick_match(&self, candidates: &[&[u8]]) -> Option<bool> {
        match *self {
            Self::Exact(lit, case) | Self::LiteralPath(lit, case) => {
                let pat = lit.as_bytes();
                Some(candidates.iter().any(|c| eq_bytes(c, pat, case)))
            }
            Self::Extension(ext, case) => {
                let pat = ext.as_bytes();
                Some(
                    candidates
                        .iter()
                        .any(|c| ends_with_bytes(c, pat, case) && !c.contains(&b'/')),
                )
            }
            Self::Prefilter {
                required_sub,
                required_suffix,
                case,
            } => {
                if required_sub.is_empty() && required_suffix.is_empty() {
                    return None;
                }
                let sub = required_sub.as_bytes();
                let suf = required_suffix.as_bytes();
                let maybe_matches = candidates.iter().any(|c| {
                    (suf.is_empty() || ends_with_bytes(c, suf, case))
                        && (sub.is_empty() || contains_bytes(c, sub, case))
                });
                if maybe_matches {
                    None
                } else {
                    Some(false)
                }
            }
        }
    }
}

// Static syntax mappings generated from /src/syntax_mapping/builtins/ by the
// build script (/build/syntax_mapping.rs).
include!(concat!(
    env!("OUT_DIR"),
    "/codegen_static_syntax_mappings.rs"
));

// The defined matcher strings are analysed at compile time and converted into
// lazily-compiled `GlobMatcher`s. This is so that the string searches are moved
// from run time to compile time, thus improving startup performance.
//
// To any future maintainer (including possibly myself) wondering why there is
// not a `BuiltinMatcher` enum that looks like this:
//
// ```
// enum BuiltinMatcher {
//     Fixed(&'static str),
//     Dynamic(Lazy<Option<String>>),
// }
// ```
//
// Because there was. I tried it and threw it out.
//
// Naively looking at the problem from a distance, this may seem like a good
// design (strongly typed etc. etc.). It would also save on compiled size by
// extracting out common behaviour into functions. But while actually
// implementing the lazy matcher compilation logic, I realised that it's most
// convenient for `BUILTIN_MAPPINGS` to have the following type:
//
// `[(Lazy<Option<GlobMatcher>>, MappingTarget); N]`
//
// The benefit for this is that operations like listing all builtin mappings
// would be effectively memoised. The caller would not have to compile another
// `GlobMatcher` for rules that they have previously visited.
//
// Unfortunately, this means we are going to have to store a distinct closure
// for each rule anyway, which makes a `BuiltinMatcher` enum a pointless layer
// of indirection.
//
// In the current implementation, the closure within each generated rule simply
// calls either `build_matcher_fixed` or `build_matcher_dynamic`, depending on
// whether the defined matcher contains dynamic segments or not.

/// Compile a fixed glob string into a glob matcher.
///
/// A failure to compile is a fatal error.
///
/// Used internally by `Lazy<Option<GlobMatcher>>`'s lazy evaluation closure.
fn build_matcher_fixed(from: &str, case: Case) -> GlobMatcher {
    make_glob_matcher(from, case).expect("A builtin fixed glob matcher failed to compile")
}

/// Join a list of matcher segments to create a glob string, replacing all
/// environment variables, then compile to a glob matcher.
///
/// Returns `None` if any replacement fails, or if the joined glob string fails
/// to compile.
///
/// Used internally by `Lazy<Option<GlobMatcher>>`'s lazy evaluation closure.
fn build_matcher_dynamic(segs: &[MatcherSegment], case: Case) -> Option<GlobMatcher> {
    // join segments
    let mut buf = String::new();
    for seg in segs {
        match seg {
            MatcherSegment::Text(s) => buf.push_str(s),
            MatcherSegment::Env(var) => {
                let replaced = env::var(var).ok()?;
                buf.push_str(&replaced);
            }
        }
    }
    // compile glob matcher
    let matcher = make_glob_matcher(&buf, case).ok()?;
    Some(matcher)
}

/// A segment of a dynamic builtin matcher.
///
/// Used internally by `Lazy<Option<GlobMatcher>>`'s lazy evaluation closure.
#[derive(Clone, Debug)]
enum MatcherSegment {
    Text(&'static str),
    Env(&'static str),
}
