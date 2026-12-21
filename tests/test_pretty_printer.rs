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
fn input_files_prints_the_same_header_as_input_file() {
    let path = "tests/examples/single-line.txt";
    let print = |add_input: &dyn Fn(&mut PrettyPrinter)| {
        let mut printer = PrettyPrinter::new();
        printer.header(true).colored_output(false).term_width(80);
        add_input(&mut printer);
        let mut output = String::new();
        printer.print_with_writer(Some(&mut output)).unwrap();
        output
    };

    let from_input_file = print(&|printer| {
        printer.input_file(path);
    });
    let from_input_files = print(&|printer| {
        printer.input_files([path]);
    });

    assert!(from_input_file.starts_with(&format!("File: {path}\n")));
    assert_eq!(from_input_files, from_input_file);
}
