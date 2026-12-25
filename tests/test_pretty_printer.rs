use bat::PrettyPrinter;

#[test]
fn input_files_match_input_file_header() {
    let path = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/tests/examples/single-line.txt"
    );

    let mut single_output = String::new();
    PrettyPrinter::new()
        .header(true)
        .colored_output(false)
        .input_file(path)
        .print_with_writer(Some(&mut single_output))
        .unwrap();

    let mut multiple_output = String::new();
    PrettyPrinter::new()
        .header(true)
        .colored_output(false)
        .input_files([path])
        .print_with_writer(Some(&mut multiple_output))
        .unwrap();

    assert!(
        multiple_output.contains("File: "),
        "output was: {multiple_output}"
    );
    assert_eq!(multiple_output, single_output);
}

#[test]
fn syntaxes() {
    let printer = PrettyPrinter::new();
    let syntaxes: Vec<String> = printer.syntaxes().map(|s| s.name).collect();

    // Just do some sanity checking
    assert!(syntaxes.contains(&"Rust".to_string()));
    assert!(syntaxes.contains(&"Java".to_string()));
    assert!(!syntaxes.contains(&"this-language-does-not-exist".to_string()));

    // This language exists but is hidden, so we should not see it; it shall
    // have been filtered out before getting to us
    assert!(!syntaxes.contains(&"Git Common".to_string()));
}
