//! Preview a small, unquoted TSV file with aligned columns.
//! Run `cargo run --example tsv < tracks.tsv` in a shell with input redirection.
//! Alignment needs two passes, so limit both the input and the padded output.

use std::io::{self, Read};

use bat::PrettyPrinter;
use unicode_width::UnicodeWidthStr;

const LIMIT: usize = 1024 * 1024;

fn align(input: &str) -> io::Result<String> {
    let mut widths = Vec::new();
    for row in input.lines() {
        for (i, cell) in row.split('\t').enumerate() {
            if cell.chars().any(char::is_control) {
                return Err(io::Error::other("unexpected control character in TSV cell"));
            }
            if i == widths.len() {
                widths.push(0);
            }
            widths[i] = widths[i].max(cell.width());
        }
    }

    let mut output = String::new();
    for row in input.lines() {
        let mut cells = row.split('\t').enumerate().peekable();
        while let Some((i, cell)) = cells.next() {
            let padding = if cells.peek().is_some() {
                widths[i] - cell.width() + 2
            } else {
                0
            };
            if output.len() + cell.len() + padding + 1 > LIMIT {
                return Err(io::Error::other("aligned preview exceeds 1 MiB"));
            }
            output.push_str(cell);
            output.extend(std::iter::repeat_n(' ', padding));
        }
        output.push('\n');
    }
    Ok(output)
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let mut input = String::new();
    io::stdin()
        .take(LIMIT as u64 + 1)
        .read_to_string(&mut input)?;
    if input.len() > LIMIT {
        return Err("TSV input exceeds 1 MiB".into());
    }
    let table = align(&input)?;
    if !PrettyPrinter::new()
        .input_from_bytes(table.as_bytes())
        .print()?
    {
        return Err("could not print TSV preview".into());
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn aligns_by_display_width_and_keeps_empty_cells() {
        let input = "名\tID\tSong\r\ne\u{301}\t\tBass\r\nsolo";
        assert_eq!(
            align(input).unwrap(),
            "名    ID  Song\ne\u{301}         Bass\nsolo\n"
        );
    }

    #[test]
    fn rejects_excessive_padding() {
        let input = format!("{}\tx\n{}", "a".repeat(4096), "\ty\n".repeat(256));
        assert!(align(&input).is_err());
    }
}
