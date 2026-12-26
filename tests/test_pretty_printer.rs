use bat::PrettyPrinter;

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

#[test]
fn header_with_zero_term_width_does_not_loop() {
    let mut output = String::new();
    let ok = PrettyPrinter::new()
        .input_from_bytes(b"hello\n")
        .header(true)
        .colored_output(false)
        .term_width(0)
        .print_with_writer(Some(&mut output))
        .expect("printing with zero term_width should succeed");

    assert!(ok);
    assert_eq!(output, "READER\nhello\n");
}
