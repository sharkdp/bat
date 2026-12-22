#![cfg(feature = "git")]

use gix::diff::blob::pipeline::{Mode, WorktreeRoots};
use gix::diff::blob::{Algorithm, HunkIter, ResourceKind};
use gix::object::tree::EntryKind;
use path_abs::PathInfo;
use std::collections::HashMap;
use std::path::Path;

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum LineChange {
    Added,
    RemovedAbove,
    RemovedBelow,
    Modified,
}

pub type LineChanges = HashMap<u32, LineChange>;

fn collect_changes_from_hunks(hunks: HunkIter) -> Option<LineChanges> {
    let mut changes: LineChanges = HashMap::new();
    for hunk in hunks {
        if hunk.before.is_empty() && !hunk.after.is_empty() {
            for line in hunk.after {
                changes.insert(line + 1, LineChange::Added);
            }
        } else if hunk.after.is_empty() && !hunk.before.is_empty() {
            if hunk.after.start == 0 {
                changes.insert(1, LineChange::RemovedAbove);
            } else {
                changes.insert(hunk.after.start, LineChange::RemovedBelow);
            }
        } else {
            for line in hunk.after {
                changes.insert(line + 1, LineChange::Modified);
            }
        }
    }

    Some(changes)
}

// The repository config can define filter commands and must not be trusted.
fn is_not_repository_config(meta: &gix::config::file::Metadata) -> bool {
    meta.source.kind() != gix::config::source::Kind::Repository
}

pub fn get_git_diff(filename: &Path) -> Option<LineChanges> {
    let filepath_absolute = filename.canonicalize().ok()?;
    let mut trust_map = gix::sec::trust::Mapping::<gix::open::Options>::default();
    trust_map.full = trust_map
        .full
        .filter_config_section(is_not_repository_config);
    trust_map.reduced = trust_map
        .reduced
        .filter_config_section(is_not_repository_config);
    let repository = gix::ThreadSafeRepository::discover_opts(
        filepath_absolute.parent().ok()?,
        Default::default(),
        trust_map,
    )
    .ok()?
    .to_thread_local();
    let repo_path_absolute = repository.workdir()?.canonicalize().ok()?;
    let filepath_relative_to_repo = gix::path::to_unix_separators_on_windows(
        gix::path::into_bstr(filepath_absolute.strip_prefix(&repo_path_absolute).ok()?).ok()?,
    );
    let index = repository.index_or_load_from_head_or_empty().ok()?;
    let index_entry = index.entry_by_path(filepath_relative_to_repo.as_ref())?;
    let mut cache = repository
        .diff_resource_cache(
            Mode::ToGit,
            WorktreeRoots {
                old_root: None,
                new_root: repository.workdir().map(Path::to_path_buf),
            },
        )
        .ok()?;
    cache
        .set_resource(
            index_entry.id,
            index_entry.mode.to_tree_entry_mode()?.kind(),
            filepath_relative_to_repo.as_ref(),
            ResourceKind::OldOrSource,
            &repository,
        )
        .ok()?;
    cache
        .set_resource(
            repository.object_hash().null(),
            EntryKind::Blob,
            filepath_relative_to_repo.as_ref(),
            ResourceKind::NewOrDestination,
            &repository,
        )
        .ok()?;
    let outcome = cache.prepare_diff().ok()?;
    let input = outcome.interned_input();
    let diff = gix::diff::blob::diff_with_slider_heuristics(Algorithm::Histogram, &input);

    let mut changes = collect_changes_from_hunks(diff.hunks())?;
    if changes.is_empty() && !outcome.old_or_new_is_derived {
        if let (Some(old), Some(new)) = (outcome.old.data.as_slice(), outcome.new.data.as_slice()) {
            if let Some(last_line) = trailing_newline_only_line(old, new) {
                changes.insert(last_line, LineChange::Modified);
            }
        }
    }
    Some(changes)
}

/// gix's line tokenizer strips line terminators, so a change that only adds or
/// removes the final line terminator produces no hunks.
fn trailing_newline_only_line(old: &[u8], new: &[u8]) -> Option<u32> {
    if old.ends_with(b"\n") == new.ends_with(b"\n") || new.is_empty() {
        return None;
    }
    let normalize = |bytes: &[u8]| -> Vec<u8> {
        let mut out = Vec::with_capacity(bytes.len());
        let mut i = 0;
        while i < bytes.len() {
            if bytes[i] == b'\r' && bytes.get(i + 1) == Some(&b'\n') {
                i += 1;
                continue;
            }
            out.push(bytes[i]);
            i += 1;
        }
        out
    };
    let mut old_normalized = normalize(old);
    let mut new_normalized = normalize(new);
    if old.ends_with(b"\n") {
        old_normalized.pop();
    } else {
        new_normalized.pop();
    }
    if old_normalized != new_normalized {
        return None;
    }
    let last_line = new.split(|&b| b == b'\n').count() - usize::from(new.ends_with(b"\n"));
    u32::try_from(last_line).ok().filter(|&line| line > 0)
}

#[cfg(test)]
mod tests {
    use super::{get_git_diff, LineChange};
    use std::path::{Path, PathBuf};
    use std::process::Command;

    fn git(repo: &Path, args: &[&str]) {
        let output = Command::new("git")
            .args(args)
            .current_dir(repo)
            .output()
            .expect("git command can run");
        assert!(
            output.status.success(),
            "git {args:?} failed\nstdout: {}\nstderr: {}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
    }

    fn setup_repo() -> tempfile::TempDir {
        let dir = tempfile::tempdir().expect("can create temporary directory");
        let repo = dir.path();
        git(repo, &["init"]);
        git(repo, &["config", "user.email", "test@test.test"]);
        git(repo, &["config", "user.name", "Test"]);
        dir
    }

    fn create_and_track_file(repo: &tempfile::TempDir, filename: &str) -> PathBuf {
        let filepath = repo.path().join(filename);
        std::fs::write(&filepath, "file\n").expect("can write file");
        git(repo.path(), &["add", filename]);
        git(repo.path(), &["commit", "-m", "initial"]);

        filepath.to_owned()
    }

    #[test]
    fn not_a_git_repository() {
        let dir = tempfile::tempdir().expect("can create temporary directory");
        let file = dir.path().join("file.txt");
        std::fs::write(&file, "line 1\n").expect("can write file");

        assert_eq!(get_git_diff(&file), None);
    }

    #[test]
    fn diff_is_calculated_in_sha256_repository() {
        let dir = tempfile::tempdir().expect("can create temporary directory");
        let repo = dir.path();
        let init = Command::new("git")
            .args(["init", "--object-format=sha256"])
            .current_dir(repo)
            .output()
            .expect("git command can run");
        if !init.status.success() {
            eprintln!("skipping: git does not support sha256 repositories");
            return;
        }
        git(repo, &["config", "user.email", "test@test.test"]);
        git(repo, &["config", "user.name", "Test"]);
        let filepath = repo.join("file.txt");
        std::fs::write(&filepath, "file\n").expect("can write file");
        git(repo, &["add", "file.txt"]);
        git(repo, &["commit", "-m", "initial"]);

        std::fs::write(&filepath, "file\nline 2 added\n").expect("can write file");

        let changes = get_git_diff(&filepath).expect("one change");
        assert_eq!(changes.get(&2), Some(&LineChange::Added));
    }

    #[test]
    fn diff_is_calculated_against_index() {
        let repo = setup_repo();
        let file = create_and_track_file(&repo, "file.txt");

        std::fs::write(&file, "line 1\nline 2 modified\n").expect("can write file");
        // Add modified file to index -> should find 0 changes but not none
        git(repo.path(), &["add", "file.txt"]);

        assert_eq!(get_git_diff(&file).expect("empty map").len(), 0);
    }

    #[test]
    fn diff_is_calculated_against_index_2() {
        let repo = setup_repo();
        let file = create_and_track_file(&repo, "file.txt");

        std::fs::write(&file, "line 1\nline 2 modified\n").expect("can write file");
        git(repo.path(), &["add", "file.txt"]);
        // modify the second line again which should show a single change
        std::fs::write(&file, "line 1\nline 2 modified again\n").expect("can write file");

        assert_eq!(get_git_diff(&file).expect("one change").len(), 1);
    }

    #[test]
    fn diff_is_calculated_correctly() {
        let repo = setup_repo();
        create_and_track_file(&repo, "committed.txt");
        let filename = "committed2.txt";
        let file = create_and_track_file(&repo, filename);

        std::fs::write(&file, "file\nline 2 added\n").expect("can write file");
        let mut changes = get_git_diff(&file).expect("multiple changes");
        assert_eq!(changes.get(&2), Some(&LineChange::Added));
        git(repo.path(), &["add", filename]);

        std::fs::write(&file, "file\nline 2 modified\n").expect("can write file");
        changes = get_git_diff(&file).expect("multiple changes");
        assert_eq!(changes.get(&2), Some(&LineChange::Modified));
        git(repo.path(), &["add", filename]);

        std::fs::write(&file, "line 2 modified\nline 3 added").expect("can write file");
        changes = get_git_diff(&file).expect("multiple changes");
        assert_eq!(changes.get(&1), Some(&LineChange::RemovedAbove));
        assert_eq!(changes.get(&2), Some(&LineChange::Added));
    }

    #[test]
    fn removing_trailing_newline_is_detected() {
        let repo = setup_repo();
        let file = create_and_track_file(&repo, "file.txt");

        std::fs::write(&file, "file").expect("can write file");

        let changes = get_git_diff(&file).expect("one change");
        assert_eq!(changes.get(&1), Some(&LineChange::Modified));
        assert_eq!(changes.len(), 1);
    }

    #[test]
    fn adding_trailing_newline_is_detected() {
        let repo = setup_repo();
        let file = repo.path().join("file.txt");
        std::fs::write(&file, "line 1\nline 2").expect("can write file");
        git(repo.path(), &["add", "file.txt"]);
        git(repo.path(), &["commit", "-m", "initial"]);

        std::fs::write(&file, "line 1\nline 2\n").expect("can write file");

        let changes = get_git_diff(&file).expect("one change");
        assert_eq!(changes.get(&2), Some(&LineChange::Modified));
        assert_eq!(changes.len(), 1);
    }

    #[test]
    fn trailing_crlf_newline_change_is_detected() {
        let repo = setup_repo();
        let file = repo.path().join("file.txt");
        std::fs::write(&file, "line 1\r\nline 2\r\n").expect("can write file");
        git(repo.path(), &["add", "file.txt"]);
        git(repo.path(), &["commit", "-m", "initial"]);

        std::fs::write(&file, "line 1\r\nline 2").expect("can write file");
        let changes = get_git_diff(&file).expect("one change");
        assert_eq!(changes.get(&2), Some(&LineChange::Modified));
        assert_eq!(changes.len(), 1);

        git(repo.path(), &["commit", "-am", "remove trailing newline"]);
        std::fs::write(&file, "line 1\r\nline 2\r\n").expect("can write file");
        let changes = get_git_diff(&file).expect("one change");
        assert_eq!(changes.get(&2), Some(&LineChange::Modified));
        assert_eq!(changes.len(), 1);
    }

    #[test]
    fn unchanged_file_has_no_line_changes() {
        let repo = setup_repo();
        let file = create_and_track_file(&repo, "file.txt");

        assert_eq!(get_git_diff(&file).expect("empty map").len(), 0);
    }

    #[test]
    fn diff_is_calculated_in_cone_sparse_checkout() {
        let repo = setup_repo();
        let file = create_and_track_file(&repo, "file.txt");
        std::fs::write(&file, "changed\n").expect("can write file");

        let sparse_checkout = Command::new("git")
            .args(["sparse-checkout", "set", "--cone"])
            .current_dir(repo.path())
            .output()
            .expect("git command can run");
        if !sparse_checkout.status.success() {
            eprintln!("skipping: git does not support cone sparse-checkout");
            return;
        }
        let changes = get_git_diff(&file).expect("one change in sparse checkout");
        assert_eq!(changes.get(&1), Some(&LineChange::Modified));

        git(repo.path(), &["sparse-checkout", "disable"]);
        let changes = get_git_diff(&file).expect("one change after sparse checkout");
        assert_eq!(changes.get(&1), Some(&LineChange::Modified));
    }

    #[cfg(unix)]
    #[test]
    fn filter_from_repository_config_is_not_executed() {
        let repo = setup_repo();
        let file = create_and_track_file(&repo, "file.txt");
        let marker = repo.path().join("marker");
        let clean = format!("touch '{}'; cat", marker.display());
        git(repo.path(), &["config", "filter.marker.clean", &clean]);
        std::fs::write(repo.path().join(".gitattributes"), "* filter=marker\n")
            .expect("can write file");
        std::fs::write(&file, "file\nline 2 added\n").expect("can write file");

        let changes = get_git_diff(&file).expect("one change");
        assert_eq!(changes.get(&2), Some(&LineChange::Added));
        assert!(!marker.exists());
    }

    #[test]
    fn faulty_git_version_does_not_panic() {
        let repo = setup_repo();
        let file = create_and_track_file(&repo, "file.txt");
        std::fs::write(&file, "line 1\nline 2 modified\n").expect("can write file");
        // changes are detected
        assert_eq!(get_git_diff(&file).expect("one change").len(), 2);
        // write invalid repositoryformatversion
        git(
            repo.path(),
            &["config", "core.repositoryformatversion", "one"],
        );
        // changes are no longer detected
        assert_eq!(get_git_diff(&file), None);
    }
}
