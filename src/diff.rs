#![cfg(feature = "git")]

use gix::bstr::BStr;
use gix::diff::blob::pipeline::{Mode, WorktreeRoots};
use gix::diff::blob::platform::resource::ByteLinesWithoutTerminator;
use gix::diff::blob::{Algorithm, HunkIter, InternedInput, Platform, ResourceKind};
use gix::filter::plumbing::driver::apply::Delay;
use gix::filter::plumbing::driver::shutdown::Mode::WaitForProcesses;
use gix::filter::plumbing::pipeline::convert::to_worktree;
use gix::object::tree::EntryKind;
use gix::worktree::IndexPersistedOrInMemory;
use path_abs::PathInfo;
use std::collections::HashMap;
use std::io::Read;
use std::path::{Path, PathBuf};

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

/// If a filter command such as Git LFS applies to the file, replace `changes` with a diff against
/// the version Git would check out. What Git stores need not have the same lines as the file.
fn changes_with_filter(
    changes: LineChanges,
    repository: &gix::Repository,
    cache: &mut Platform,
    id: gix::ObjectId,
    relative_path: &BStr,
    file: &Path,
) -> Option<LineChanges> {
    let mut matches = cache.attr_stack.selected_attribute_matches(["filter"]);
    let attributes = cache
        .attr_stack
        .at_entry(relative_path, None, &repository.objects)
        .ok()?;
    attributes.matching_attributes(&mut matches);
    let filter = &mut cache.filter.worktree_filter;
    let drivers = &filter.options_mut().drivers;
    let has_filter = matches.iter_selected().any(|attribute| {
        let name = attribute.assignment.state.as_bstr();
        name.is_some_and(|name| drivers.iter().any(|driver| driver.name == name))
    });
    if !has_filter {
        return Some(changes);
    }

    let stored = repository.find_object(id).ok()?;
    let mut old = Vec::new();
    filter
        .convert_to_worktree(
            &stored.data,
            relative_path,
            &mut |_, matches| {
                attributes.matching_attributes(matches);
            },
            to_worktree::Options {
                can_delay: Delay::Forbid,
                unknown_encoding: to_worktree::UnknownEncoding::Fail,
            },
        )
        .ok()?
        .read_to_end(&mut old)
        .ok()?;
    let new = std::fs::read(file).ok()?;
    let input = InternedInput::new(
        ByteLinesWithoutTerminator::new(&old),
        ByteLinesWithoutTerminator::new(&new),
    );
    let diff = gix::diff::blob::diff_with_slider_heuristics(Algorithm::Histogram, &input);

    collect_changes_from_hunks(diff.hunks())
}

/// Computes the Git changes of files. The repository of the last file is kept open, because reading
/// the index of a large repository takes much longer than comparing a file with it.
#[derive(Default)]
pub struct GitDiff {
    last_repository: Option<OpenRepository>,
    /// Whether more files follow. If not, the index does not need to stay in memory while printing.
    pub keep_repository: bool,
}

impl GitDiff {
    pub fn get(&mut self, filename: &Path) -> Option<LineChanges> {
        let changes = self.compare_with_index(filename);
        if !self.keep_repository {
            self.last_repository = None;
        }
        changes
    }

    fn compare_with_index(&mut self, filename: &Path) -> Option<LineChanges> {
        let filepath_absolute = filename.canonicalize().ok()?;
        let directory = filepath_absolute.parent().ok()?;

        // Always search for the repository. A subdirectory can be a repository of its own.
        let (path, _) = gix::discover::upwards(directory).ok()?;
        let location = path.into_repository_and_work_tree_directories();

        let mut repository = match self.last_repository.take() {
            Some(repository) if repository.location == location => repository,
            _ => OpenRepository::new(directory, location)?,
        };
        let changes = repository.diff(&filepath_absolute);
        if changes.is_none() {
            // Do not reuse a filter process that may have failed for this file.
            let filter = &mut repository.cache.filter.worktree_filter;
            let _ = filter.driver_state_mut().shutdown(WaitForProcesses);
        }
        // Drop the contents of the file, but keep the index.
        repository.cache.clear_resource_cache();
        self.last_repository = Some(repository);

        changes
    }
}

struct OpenRepository {
    /// The Git directory and the worktree directory
    location: (PathBuf, Option<PathBuf>),
    workdir: PathBuf,
    repository: gix::Repository,
    index: IndexPersistedOrInMemory,
    cache: Platform,
}

impl OpenRepository {
    fn new(directory: &Path, location: (PathBuf, Option<PathBuf>)) -> Option<Self> {
        let mut trust_map = gix::sec::trust::Mapping::<gix::open::Options>::default();
        for options in [&mut trust_map.full, &mut trust_map.reduced] {
            *options = std::mem::take(options)
                .filter_config_section(is_not_repository_config)
                // Like Git, do not hash the whole index just to read it.
                .config_overrides(["index.skipHash=true"]);
        }
        let repository =
            gix::ThreadSafeRepository::discover_opts(directory, Default::default(), trust_map)
                .ok()?
                .to_thread_local();
        let workdir = repository.workdir()?.canonicalize().ok()?;
        let index = repository.index_or_load_from_head_or_empty().ok()?;
        let cache = repository
            .diff_resource_cache(
                Mode::ToGit,
                WorktreeRoots {
                    old_root: None,
                    new_root: repository.workdir().map(Path::to_path_buf),
                },
            )
            .ok()?;

        Some(Self {
            location,
            workdir,
            repository,
            index,
            cache,
        })
    }

    fn diff(&mut self, filepath_absolute: &Path) -> Option<LineChanges> {
        let filepath_relative_to_repo = gix::path::to_unix_separators_on_windows(
            gix::path::into_bstr(filepath_absolute.strip_prefix(&self.workdir).ok()?).ok()?,
        );
        let index_entry = self
            .index
            .entry_by_path(filepath_relative_to_repo.as_ref())?;
        self.cache
            .set_resource(
                index_entry.id,
                index_entry.mode.to_tree_entry_mode()?.kind(),
                filepath_relative_to_repo.as_ref(),
                ResourceKind::OldOrSource,
                &self.repository,
            )
            .ok()?;
        self.cache
            .set_resource(
                self.repository.object_hash().null(),
                EntryKind::Blob,
                filepath_relative_to_repo.as_ref(),
                ResourceKind::NewOrDestination,
                &self.repository,
            )
            .ok()?;
        let diff = gix::diff::blob::diff_with_slider_heuristics(
            Algorithm::Histogram,
            &self.cache.prepare_diff().ok()?.interned_input(),
        );

        let changes = collect_changes_from_hunks(diff.hunks())?;
        if changes.is_empty() {
            return Some(changes);
        }

        changes_with_filter(
            changes,
            &self.repository,
            &mut self.cache,
            index_entry.id,
            filepath_relative_to_repo.as_ref(),
            filepath_absolute,
        )
    }
}

#[cfg(test)]
mod tests {
    use super::{GitDiff, LineChange, LineChanges};
    use std::path::{Path, PathBuf};
    use std::process::Command;

    fn get_git_diff(file: &Path) -> Option<LineChanges> {
        GitDiff::default().get(file)
    }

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

    #[test]
    fn one_git_diff_handles_files_of_several_repositories() {
        let outer = setup_repo();
        let outer_file = create_and_track_file(&outer, "outer.txt");
        let other = setup_repo();
        let other_file = create_and_track_file(&other, "other.txt");

        let nested = outer.path().join("nested");
        std::fs::create_dir(&nested).expect("can create directory");
        git(&nested, &["init"]);
        let nested_file = nested.join("nested.txt");
        std::fs::write(&nested_file, "file\n").expect("can write file");
        git(&nested, &["add", "nested.txt"]);

        let untracked_file = outer.path().join("untracked.txt");
        std::fs::write(&untracked_file, "file\n").expect("can write file");
        let outside = tempfile::tempdir().expect("can create temporary directory");
        let outside_file = outside.path().join("outside.txt");
        std::fs::write(&outside_file, "file\n").expect("can write file");

        std::fs::write(&outer_file, "file\nouter\n").expect("can write file");
        std::fs::write(&nested_file, "nested\nfile\n").expect("can write file");

        let mut git_diff = GitDiff {
            keep_repository: true,
            ..Default::default()
        };
        for _ in 0..2 {
            assert_eq!(
                git_diff.get(&outer_file),
                Some(LineChanges::from([(2, LineChange::Added)]))
            );
            assert_eq!(
                git_diff.get(&nested_file),
                Some(LineChanges::from([(1, LineChange::Added)]))
            );
            assert_eq!(git_diff.get(&outside_file), None);
            assert_eq!(git_diff.get(&untracked_file), None);
            assert_eq!(git_diff.get(&other_file), Some(LineChanges::new()));
            assert!(git_diff.last_repository.is_some());
        }

        // The last file does not leave a repository behind, wherever it is
        git_diff.keep_repository = false;
        assert_eq!(git_diff.get(&outside_file), None);
        assert!(git_diff.last_repository.is_none());
    }
}
