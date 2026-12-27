use std::convert::TryInto;
use std::fs;
use std::io::Write;
use std::path::Path;

use syntect::highlighting::ThemeSet;
use syntect::parsing::{SyntaxSet, SyntaxSetBuilder};

use crate::assets::*;
use acknowledgements::build_acknowledgements;

mod acknowledgements;

pub fn build(
    source_dir: &Path,
    include_integrated_assets: bool,
    include_acknowledgements: bool,
    target_dir: &Path,
    current_version: &str,
    progress: &mut dyn Write,
) -> Result<()> {
    let theme_set = build_theme_set(source_dir, include_integrated_assets, progress)?;

    let syntax_set_builder =
        build_syntax_set_builder(source_dir, include_integrated_assets, progress)?;

    let syntax_set = syntax_set_builder.build();

    let acknowledgements = build_acknowledgements(source_dir, include_acknowledgements)?;

    print_unlinked_contexts(&syntax_set, progress)?;

    write_assets(
        &theme_set,
        &syntax_set,
        &acknowledgements,
        target_dir,
        current_version,
        progress,
    )
}

fn build_theme_set(
    source_dir: &Path,
    include_integrated_assets: bool,
    progress: &mut dyn Write,
) -> Result<LazyThemeSet> {
    let mut theme_set = if include_integrated_assets {
        crate::assets::get_integrated_themeset().try_into()?
    } else {
        ThemeSet::new()
    };

    let theme_dir = source_dir.join("themes");
    if theme_dir.exists() {
        let res = theme_set.add_from_folder(&theme_dir);
        if let Err(err) = res {
            writeln!(
                progress,
                "Failed to load one or more themes from '{}' (reason: '{err}')",
                theme_dir.to_string_lossy(),
            )?;
        }
    } else {
        writeln!(
            progress,
            "No themes were found in '{}', using the default set",
            theme_dir.to_string_lossy()
        )?;
    }

    theme_set.try_into()
}

fn build_syntax_set_builder(
    source_dir: &Path,
    include_integrated_assets: bool,
    progress: &mut dyn Write,
) -> Result<SyntaxSetBuilder> {
    let mut syntax_set_builder = if !include_integrated_assets {
        let mut builder = syntect::parsing::SyntaxSetBuilder::new();
        builder.add_plain_text_syntax();
        builder
    } else {
        from_binary::<SyntaxSet>(get_serialized_integrated_syntaxset(), COMPRESS_SYNTAXES)
            .into_builder()
    };

    let syntax_dir = source_dir.join("syntaxes");
    if syntax_dir.exists() {
        reject_recursive_syntax_definitions(&syntax_dir)?;
        syntax_set_builder.add_from_folder(syntax_dir, true)?;
    } else {
        writeln!(
            progress,
            "No syntaxes were found in '{}', using the default set.",
            syntax_dir.to_string_lossy()
        )?;
    }

    Ok(syntax_set_builder)
}

/// Reject a syntax that includes itself by scope before handing it to syntect.
///
/// syntect resolves `include: scope:...` references while highlighting. A custom
/// syntax whose `scope` is the same value as an included scope can therefore
/// recurse indefinitely and consume all available memory. Failing the cache
/// build keeps malformed user assets from taking down the process later.
fn reject_recursive_syntax_definitions(syntax_dir: &Path) -> Result<()> {
    for entry in walkdir::WalkDir::new(syntax_dir) {
        let entry = entry.map_err(|err| format!("Could not inspect syntax definitions: {err}"))?;
        if !entry.file_type().is_file() {
            continue;
        }

        let path = entry.path();
        let Ok(contents) = fs::read_to_string(path) else {
            continue;
        };
        let mut scope = None;
        let mut includes = Vec::new();
        for line in contents.lines() {
            let line = line.split_once('#').map_or(line, |(line, _)| line).trim();
            if let Some(value) = line.strip_prefix("scope:") {
                scope = Some(value.trim().trim_matches(['\"', '\'']));
            } else if let Some(value) = line.strip_prefix("- include: scope:") {
                includes.push(value.trim().trim_matches(['\"', '\'']));
            } else if let Some(value) = line.strip_prefix("include: scope:") {
                includes.push(value.trim().trim_matches(['\"', '\'']));
            }
        }

        if let Some(scope) = scope {
            if includes.contains(&scope) {
                return Err(format!(
                    "Syntax definition '{}' includes its own scope '{}'",
                    path.to_string_lossy(),
                    scope
                )
                .into());
            }
        }
    }
    Ok(())
}

fn print_unlinked_contexts(syntax_set: &SyntaxSet, progress: &mut dyn Write) -> Result<()> {
    let missing_contexts = syntax_set.find_unlinked_contexts();
    if !missing_contexts.is_empty() {
        writeln!(progress, "Some referenced contexts could not be found!")?;
        for context in missing_contexts {
            writeln!(progress, "- {context}")?;
        }
    }
    Ok(())
}

fn write_assets(
    theme_set: &LazyThemeSet,
    syntax_set: &SyntaxSet,
    acknowledgements: &Option<String>,
    target_dir: &Path,
    current_version: &str,
    progress: &mut dyn Write,
) -> Result<()> {
    let _ = std::fs::create_dir_all(target_dir);
    asset_to_cache(
        theme_set,
        &target_dir.join("themes.bin"),
        "theme set",
        COMPRESS_THEMES,
        progress,
    )?;
    asset_to_cache(
        syntax_set,
        &target_dir.join("syntaxes.bin"),
        "syntax set",
        COMPRESS_SYNTAXES,
        progress,
    )?;

    if let Some(acknowledgements) = acknowledgements {
        asset_to_cache(
            acknowledgements,
            &target_dir.join("acknowledgements.bin"),
            "acknowledgements",
            COMPRESS_ACKNOWLEDGEMENTS,
            progress,
        )?;
    }

    write!(
        progress,
        "Writing metadata to folder {} ... ",
        target_dir.to_string_lossy()
    )?;
    crate::assets_metadata::AssetsMetadata::new(current_version).save_to_folder(target_dir)?;
    writeln!(progress, "okay")?;

    Ok(())
}

pub(crate) fn asset_to_contents<T: serde::Serialize>(
    asset: &T,
    description: &str,
    compressed: bool,
) -> Result<Vec<u8>> {
    let mut contents = vec![];
    if compressed {
        bincode::serialize_into(
            flate2::write::ZlibEncoder::new(&mut contents, flate2::Compression::best()),
            asset,
        )
    } else {
        bincode::serialize_into(&mut contents, asset)
    }
    .map_err(|_| format!("Could not serialize {description}"))?;
    Ok(contents)
}

fn asset_to_cache<T: serde::Serialize>(
    asset: &T,
    path: &Path,
    description: &str,
    compressed: bool,
    progress: &mut dyn Write,
) -> Result<()> {
    write!(
        progress,
        "Writing {description} to {} ... ",
        path.to_string_lossy()
    )?;
    let contents = asset_to_contents(asset, description, compressed)?;
    std::fs::write(path, &contents[..])
        .map_err(|_| format!("Could not save {description} to {}", path.to_string_lossy()))?;
    writeln!(progress, "okay")?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::reject_recursive_syntax_definitions;

    #[test]
    fn rejects_a_syntax_that_includes_its_own_scope() {
        let dir = tempfile::tempdir().expect("create temporary syntax directory");
        std::fs::write(
            dir.path().join("recursive.sublime-syntax"),
            "scope: source.recursive\ncontexts:\n  main:\n    - include: scope:source.recursive\n",
        )
        .expect("write recursive syntax");

        let error = reject_recursive_syntax_definitions(dir.path())
            .expect_err("recursive syntax should be rejected")
            .to_string();
        assert!(error.contains("includes its own scope 'source.recursive'"));
    }

    #[test]
    fn accepts_a_syntax_that_includes_another_scope() {
        let dir = tempfile::tempdir().expect("create temporary syntax directory");
        std::fs::write(
            dir.path().join("valid.sublime-syntax"),
            "scope: source.valid\ncontexts:\n  main:\n    - include: scope:source.rust\n",
        )
        .expect("write valid syntax");

        reject_recursive_syntax_definitions(dir.path()).expect("valid syntax should be accepted");
    }
}
