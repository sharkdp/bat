use std::io::Read;

use bat::assets::HighlightingAssets;
use bat::config::Config;
use bat::controller::Controller;
use bat::input::Input;
use bat::output::OutputHandle;
use bat::style::{StyleComponent, StyleComponents};
use bat::WrappingMode;

fn render(config: &Config, reader: impl Read) -> String {
    let assets = HighlightingAssets::from_binary();
    let mut output = String::new();
    Controller::new(config, &assets)
        .run(
            vec![Input::from_reader(Box::new(reader))],
            Some(&mut OutputHandle::FmtWrite(&mut output)),
        )
        .unwrap();
    output
}

#[test]
fn partial_reads_keep_the_same_output_as_a_single_write() {
    // Chaining readers makes each part arrive in a separate read, without sleeps.
    for wrapping_mode in [
        WrappingMode::NoWrapping(true),
        WrappingMode::Character,
        WrappingMode::Word,
    ] {
        let config = Config {
            unbuffered: true,
            wrapping_mode,
            term_width: 12,
            tab_width: 4,
            squeeze_lines: Some(1),
            style_components: StyleComponents::new(&[StyleComponent::Grid]),
            ..Default::default()
        };
        let parts = "ready\nBuild"
            .as_bytes()
            .chain("ing\tproject".as_bytes())
            .chain("\n\n\nlast".as_bytes());
        assert_eq!(
            render(&config, parts),
            render(&config, "ready\nBuilding\tproject\n\n\nlast".as_bytes()),
            "{wrapping_mode:?}"
        );
    }
}

#[test]
fn split_crlf_and_progress_updates() {
    let config = Config {
        unbuffered: true,
        term_width: 80,
        wrapping_mode: WrappingMode::Character,
        ..Default::default()
    };
    let parts = b"ready\n10%\r"
        .as_slice()
        .chain(b"20%\r".as_slice())
        .chain(b"\ndone".as_slice());
    assert_eq!(render(&config, parts), "ready\n10%\n20%\ndone\n");

    let parts = b"ready\n\r10%"
        .as_slice()
        .chain(b"\r20%".as_slice())
        .chain(b"\ndone\n".as_slice());
    assert_eq!(render(&config, parts), "ready\n\r10%\n\r20%\ndone\n");
}

#[test]
fn word_wrap_after_a_flushed_space() {
    let config = Config {
        unbuffered: true,
        term_width: 12,
        wrapping_mode: WrappingMode::Word,
        ..Default::default()
    };
    let parts = b"ready\nThe large "
        .as_slice()
        .chain(b"elephant\n".as_slice());
    assert_eq!(render(&config, parts), "ready\nThe large \nelephant\n");
}

#[test]
fn word_wrap_keeps_partial_indentation() {
    let config = Config {
        unbuffered: true,
        term_width: 12,
        wrapping_mode: WrappingMode::Word,
        ..Default::default()
    };
    let parts = b"ready\n   "
        .as_slice()
        .chain(b"  ".as_slice())
        .chain(b"abcdefgh\n".as_slice());
    assert_eq!(render(&config, parts), "ready\n     abcdefg\nh\n");
}

#[test]
fn squeeze_counts_a_split_blank_crlf_once() {
    let config = Config {
        unbuffered: true,
        term_width: 12,
        wrapping_mode: WrappingMode::Character,
        squeeze_lines: Some(1),
        ..Default::default()
    };
    let parts = b"ready\n\r".as_slice().chain(b"\n\r\nend\n".as_slice());
    assert_eq!(render(&config, parts), "ready\n\nend\n");
}
