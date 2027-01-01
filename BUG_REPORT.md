# Bug investigation report

## Scope

The current `master` checkout was inspected at commit
`486090bdb6aa222eef5fe41dc5d7b10315ba0ba2`. Two focused integration tests were
added to `tests/integration_tests.rs`.

## Test results

Both new tests failed on the original code and pass after the fixes below.

### 1. Multiple `--file-name` values with stdin

Test: `filename_multiple_stdin_err`

Command:

```text
bat --no-config --decorations=always --style=header \
  --file-name=foo --file-name=bar
```

Stdin:

```text
stdin
```

Observed:

```text
code=0
stdout:
File: foo
stdin
```

The second filename is silently ignored. The test expects the command to fail
with `Must be one file name per input type.` because the existing file-input
validation already rejects mismatched filename/input counts.

Fix: `App::inputs` now treats implicit stdin as one input and rejects a
filename count that differs from the input count.

Submission readiness: **fixed and test-covered**. The existing validation
already establishes the intended mismatch behavior; the fix extends it to the
implicit stdin case.

### 2. Unicode tab expansion uses byte width

Test: `tabs_8_uses_terminal_columns_for_unicode`

Input:

```text
界<TAB>X
```

Command:

```text
bat --no-config --tabs=8 --style=plain --decorations=always \
  --color=never --paging=never
```

Expected:

```text
界      X
```

Observed:

```text
界     X
```

`界` occupies two terminal columns, so a tab at column 2 with a width of 8
should insert six spaces. The current code counts the three UTF-8 bytes of
`界`, so it inserts five spaces.

Fix: `expand_tabs` now calculates cursor positions from grapheme display width
instead of UTF-8 byte length. The shared width helper is also used by the
printer, keeping control-character and Unicode-width behavior consistent.

Submission readiness: **fixed and test-covered**. The test is focused and the
failure was deterministic.

## Validation

- Targeted tests: both pass.
- `cargo fmt --all -- --check`: pass.
- `git diff --check`: pass.
- Complete Rust test suite: pass.
  - 183 library tests
  - 12 binary tests
  - 333 integration tests (2 ignored)
  - 27 snapshot tests
  - remaining auxiliary/doc tests

## Submission status

Both bugs are fixed, covered by focused regression tests, and validated by the
complete test suite. The changes are ready to submit as a PR.
