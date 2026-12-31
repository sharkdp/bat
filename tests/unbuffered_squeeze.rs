use std::io::Read;

use bat::assets::HighlightingAssets;
use bat::config::Config;
use bat::controller::Controller;
use bat::input::Input;
use bat::output::OutputHandle;

#[test]
fn squeeze_keeps_the_newline_of_a_partial_record() {
    let assets = HighlightingAssets::from_binary();
    for (limit, tail, expected) in [
        (0, "\n\n\nDone\n", "ready\nBuilding\nDone\n"),
        (1, "\n\n\nDone\n", "ready\nBuilding\n\nDone\n"),
        (1, "\r\n\r\n\r\nDone\r\n", "ready\nBuilding\r\n\r\nDone\r\n"),
    ] {
        let config = Config {
            loop_through: true,
            unbuffered: true,
            squeeze_lines: Some(limit),
            ..Default::default()
        };
        // The newline ending Building arrives in a separate read.
        let reader = b"ready\nBuilding".as_slice().chain(tail.as_bytes());
        let mut output = Vec::new();
        Controller::new(&config, &assets)
            .run(
                vec![Input::from_reader(Box::new(reader))],
                Some(&mut OutputHandle::IoWrite(&mut output)),
            )
            .unwrap();
        assert_eq!(output, expected.as_bytes());
    }
}
