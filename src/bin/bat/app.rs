use std::collections::HashSet;
use std::env;
use std::io::IsTerminal;
use std::path::{Path, PathBuf};
use std::str::FromStr;

use crate::{
    clap_app,
    config::{get_args_from_config_file, get_args_from_env_opts_var, get_args_from_env_vars},
};
use bat::style::StyleComponentList;
use bat::theme::{theme, ThemeName, ThemeOptions, ThemePreference};
use bat::BinaryBehavior;
use bat::StripAnsiMode;
use clap::ArgMatches;

use console::Term;

use crate::input::{new_file_input, new_stdin_input};
use bat::{
    bat_warning,
    config::{Config, VisibleLines},
    error::*,
    input::Input,
    line_range::{HighlightedLineRanges, LineRange, LineRanges},
    style::{StyleComponent, StyleComponents},
    MappingTarget, NonprintableNotation, PagingMode, SyntaxMapping, WrappingMode,
};

fn is_truecolor_terminal() -> bool {
    env::var("COLORTERM")
        .map(|colorterm| colorterm == "truecolor" || colorterm == "24bit")
        .unwrap_or(false)
}

pub fn env_no_color() -> bool {
    env::var_os("NO_COLOR").is_some_and(|x| !x.is_empty())
}

fn parse_strip_ansi_value(raw: Option<&str>, flag_name: &str) -> StripAnsiMode {
    match raw {
        Some("never") | None => StripAnsiMode::Never,
        Some("always") => StripAnsiMode::Always,
        Some("auto") => StripAnsiMode::Auto,
        _ => unreachable!("other values for {flag_name} are not allowed"),
    }
}

enum HelpType {
    Short,
    Long,
}

pub struct App {
    pub matches: ArgMatches,
    interactive_output: bool,
    /// True if -n / --number was passed on the command line
    /// (not from config file or environment variables).
    /// This is used to honor the flag when piping output, similar to `cat -n`.
    number_from_cli: bool,
    /// True if -b / --number-nonblank was passed on the command line
    /// (not from config file or environment variables).
    /// This is used to honor the flag when piping output, similar to `cat -b`.
    number_nonblank_from_cli: bool,
}

/// True if stdout is attached to an interactive terminal. On Windows this also
/// recognizes mintty/MSYS2 and Cygwin pseudo-terminals, which expose stdout as
/// a named pipe that `std::io::IsTerminal` does not report as a terminal.
/// Regular pipes (e.g. `bat file | grep`) are not affected.
fn is_interactive_output() -> bool {
    std::io::stdout().is_terminal() || Term::stdout().features().is_msys_tty()
}

impl App {
    pub fn new() -> Result<Self> {
        #[cfg(windows)]
        let _ = nu_ansi_term::enable_ansi_support();

        let interactive_output = is_interactive_output();

        // Parse the original command line separately from config and environment arguments.
        // Using clap here keeps CLI-only detection consistent with the final parser, including
        // option terminators, combined short flags, and options that take values.
        let cli_matches = Self::cli_matches(interactive_output);
        let number_from_cli = cli_matches.get_flag("number");
        let number_nonblank_from_cli = cli_matches.get_flag("number-nonblank");

        let matches = Self::matches(interactive_output, &cli_matches)?;

        if matches.get_flag("help") {
            let help_type = if wild::args_os().any(|arg| arg == "--help") {
                HelpType::Long
            } else {
                HelpType::Short
            };

            let paging_mode = Self::paging_mode_from_matches(&matches, interactive_output, &[]);

            let use_color = match matches.get_one::<String>("color").map(|s| s.as_str()) {
                Some("always") => true,
                Some("never") => false,
                // auto: use color if interactive, unless NO_COLOR is set
                _ => {
                    interactive_output
                        && (!env_no_color() || matches.get_flag("force-colorization"))
                }
            };

            let pager = matches.get_one::<String>("pager").map(|s| s.as_str());
            let theme_options = Self::theme_options_from_matches(&matches);
            let use_custom_assets = !matches.get_flag("no-custom-assets");

            Self::display_help(
                interactive_output,
                help_type,
                paging_mode,
                use_color,
                pager,
                theme_options,
                use_custom_assets,
            )?;
            std::process::exit(0);
        }

        Ok(App {
            matches,
            interactive_output,
            number_from_cli,
            number_nonblank_from_cli,
        })
    }

    fn display_help(
        interactive_output: bool,
        help_type: HelpType,
        paging_mode: PagingMode,
        use_color: bool,
        pager: Option<&str>,
        theme_options: ThemeOptions,
        use_custom_assets: bool,
    ) -> Result<()> {
        use crate::assets::assets_from_cache_or_binary;
        use crate::directories::PROJECT_DIRS;
        use bat::{
            config::Config,
            controller::Controller,
            input::Input,
            style::{StyleComponent, StyleComponents},
            theme::theme,
        };

        let mut cmd = clap_app::build_app(interactive_output);
        let help_text = match help_type {
            HelpType::Short => cmd.render_help().to_string(),
            HelpType::Long => cmd.render_long_help().to_string(),
        };

        let inputs: Vec<Input> = vec![Input::from_reader(Box::new(help_text.as_bytes()))];

        let help_config = Config {
            style_components: StyleComponents::new(StyleComponent::Plain.components(false)),
            paging_mode,
            pager,
            colored_output: use_color,
            true_color: is_truecolor_terminal(),
            language: if use_color { Some("help") } else { None },
            theme: theme(theme_options).to_string(),
            ..Default::default()
        };

        let cache_dir = PROJECT_DIRS.cache_dir();
        let config_dir = PROJECT_DIRS.config_dir();
        let assets = assets_from_cache_or_binary(use_custom_assets, config_dir, cache_dir)?;
        Controller::new(&help_config, &assets)
            .run(inputs, None)
            .ok();

        Ok(())
    }

    /// True if the CLI requested an option that only prints information about
    /// bat and must keep working even when the config file or option env vars
    /// contain invalid arguments.
    fn info_flag_requested(cli_matches: &ArgMatches) -> bool {
        [
            "config-file",
            "generate-config-file",
            "config-dir",
            "cache-dir",
            "acknowledgements",
            "diagnostic",
        ]
        .iter()
        .any(|id| {
            cli_matches
                .try_get_one::<bool>(id)
                .ok()
                .flatten()
                .copied()
                .unwrap_or(false)
        }) || matches!(cli_matches.try_get_one::<String>("completion"), Ok(Some(_)))
    }

    fn cli_matches(interactive_output: bool) -> ArgMatches {
        clap_app::build_app(interactive_output).get_matches_from(wild::args_os())
    }

    fn matches(interactive_output: bool, cli_matches: &ArgMatches) -> Result<ArgMatches> {
        if Self::info_flag_requested(cli_matches) || cli_matches.subcommand_name() == Some("cache")
        {
            // Skip the config file and env vars
            let args = wild::args_os().collect::<Vec<_>>();
            return Ok(clap_app::build_app(interactive_output).get_matches_from(args));
        }

        // Check if help was requested - help should read the config file but be
        // forgiving of invalid arguments (so configured theme etc. can be used)
        let help_requested = cli_matches.get_flag("help");

        // Build arguments with config file
        let mut cli_args = wild::args_os();

        let mut args = if cli_matches.get_flag("no-config") {
            // Skip the arguments in bats config file when --no-config is present
            Vec::new()
        } else {
            // Read arguments from bats config file
            let config_args = match get_args_from_env_opts_var() {
                Some(result) => result,
                None => get_args_from_config_file(),
            };

            // For help, ignore config file parse errors (use empty config instead)
            // For non-help, propagate the error
            if help_requested {
                config_args.unwrap_or_default()
            } else {
                config_args.map_err(|_| "Could not parse configuration file")?
            }
        };

        // Selected env vars supersede config vars
        args.extend(get_args_from_env_vars());

        // Put the zero-th CLI argument (program name) first
        args.insert(0, cli_args.next().unwrap());

        // .. and the rest at the end
        cli_args.for_each(|a| args.push(a));

        // For help, try parsing with config and env vars, and if clap fails
        // (e.g., an invalid argument in either), fall back to just the CLI args
        if help_requested {
            let app = clap_app::build_app(interactive_output);
            match app.try_get_matches_from(args) {
                Ok(matches) => Ok(matches),
                Err(_) => {
                    let fallback_args = wild::args_os().collect::<Vec<_>>();
                    Ok(clap_app::build_app(interactive_output).get_matches_from(fallback_args))
                }
            }
        } else {
            Ok(clap_app::build_app(interactive_output).get_matches_from(args))
        }
    }

    fn paging_mode_from_matches(
        matches: &ArgMatches,
        interactive_output: bool,
        inputs: &[Input],
    ) -> PagingMode {
        let extra_plain = matches.get_count("plain") > 1;
        let plain_last_index = matches
            .indices_of("plain")
            .and_then(Iterator::max)
            .unwrap_or_default();
        let paging_last_index = matches
            .indices_of("paging")
            .and_then(Iterator::max)
            .unwrap_or_default();

        match matches.get_one::<String>("paging").map(|s| s.as_str()) {
            Some("always") => {
                // Disable paging if the second -p (or -pp) is specified after --paging=always
                if extra_plain && plain_last_index > paging_last_index {
                    PagingMode::Never
                } else {
                    PagingMode::Always
                }
            }
            Some("never") => PagingMode::Never,
            Some("auto") | None => {
                // If we have -pp as an option when in auto mode, the pager should be disabled.
                if extra_plain || matches.get_flag("no-paging") {
                    PagingMode::Never
                } else if inputs.iter().any(Input::is_stdin)
                    // ignore stdin when --list-themes is used because in that case no input will be read anyways
                    && !matches.get_flag("list-themes")
                {
                    // If we are reading from stdin, only enable paging if we write to an
                    // interactive terminal and if we do not *read* from an interactive
                    // terminal.
                    if interactive_output && !std::io::stdin().is_terminal() {
                        PagingMode::QuitIfOneScreen
                    } else {
                        PagingMode::Never
                    }
                } else if interactive_output {
                    PagingMode::QuitIfOneScreen
                } else {
                    PagingMode::Never
                }
            }
            _ => unreachable!("other values for --paging are not allowed"),
        }
    }

    pub fn config(&self, inputs: &[Input]) -> Result<Config<'_>> {
        let style_components = self.style_components()?;

        let paging_mode =
            Self::paging_mode_from_matches(&self.matches, self.interactive_output, inputs);

        let mut syntax_mapping = SyntaxMapping::new();

        if let Some(values) = self.matches.get_many::<String>("ignored-suffix") {
            for suffix in values {
                syntax_mapping.insert_ignored_suffix(suffix);
            }
        }

        if let Some(values) = self.matches.get_many::<String>("map-syntax") {
            // later args take precedence over earlier ones, hence `.rev()`
            // see: https://github.com/sharkdp/bat/pull/2755#discussion_r1456416875
            for from_to in values.rev() {
                // The glob can contain colons itself, e.g. after a drive letter on Windows.
                let Some((from, to)) = from_to.rsplit_once(':') else {
                    return Err("Invalid syntax mapping. The format of the -m/--map-syntax option is '<glob-pattern>:<syntax-name>'. For example: '*.cpp:C++'.".into());
                };

                syntax_mapping.insert(from, MappingTarget::MapTo(to))?;
            }
        }

        let maybe_term_width = self
            .matches
            .get_one::<String>("terminal-width")
            .and_then(|w| {
                if w.starts_with('+') || w.starts_with('-') {
                    // Treat argument as a delta to the current terminal width
                    w.parse().ok().map(|delta: i16| {
                        let old_width: u16 = Term::stdout().size().1;
                        let new_width: i32 = i32::from(old_width) + i32::from(delta);

                        if new_width <= 0 {
                            old_width as usize
                        } else {
                            new_width as usize
                        }
                    })
                } else {
                    w.parse().ok()
                }
            });

        // Output that is not a terminal is passed through unchanged, unless colors or
        // decorations are forced, or line numbers were asked for on the command line.
        let forces_decorated_output = self.interactive_output
            || self.matches.get_one::<String>("color").map(|s| s.as_str()) == Some("always")
            || self
                .matches
                .get_one::<String>("decorations")
                .map(|s| s.as_str())
                == Some("always")
            || self.matches.get_flag("force-colorization");
        let numbers_piped_output =
            !forces_decorated_output && (self.number_from_cli || self.number_nonblank_from_cli);

        Ok(Config {
            true_color: is_truecolor_terminal(),
            language: self
                .matches
                .get_one::<String>("language")
                .map(|s| s.as_str())
                .or_else(|| {
                    if self.matches.get_flag("show-all") {
                        Some("show-nonprintable")
                    } else {
                        None
                    }
                }),
            fallback_syntax: self
                .matches
                .get_one::<String>("fallback-syntax")
                .map(|s| s.as_str()),
            show_nonprintable: self.matches.get_flag("show-all"),
            nonprintable_notation: match self
                .matches
                .get_one::<String>("nonprintable-notation")
                .map(|s| s.as_str())
            {
                Some("unicode") => NonprintableNotation::Unicode,
                Some("caret") => NonprintableNotation::Caret,
                _ => unreachable!("other values for --nonprintable-notation are not allowed"),
            },
            binary: match self.matches.get_one::<String>("binary").map(|s| s.as_str()) {
                // Numbered piped output keeps binary content, like unnumbered piped output
                // does, unless `--binary=no-printing` was given.
                Some("no-printing")
                    if numbers_piped_output
                        && self.matches.value_source("binary")
                            == Some(clap::parser::ValueSource::DefaultValue) =>
                {
                    BinaryBehavior::AsText
                }
                Some("as-text") => BinaryBehavior::AsText,
                Some("no-printing") => BinaryBehavior::NoPrinting,
                _ => unreachable!("other values for --binary are not allowed"),
            },
            wrapping_mode: {
                if self.matches.get_flag("chop-long-lines") {
                    WrappingMode::NoWrapping(true)
                } else {
                    match self.matches.get_one::<String>("wrap").map(|s| s.as_str()) {
                        Some("character") => WrappingMode::Character,
                        Some("word") => WrappingMode::Word,
                        Some("never") => WrappingMode::NoWrapping(true),
                        Some("auto") | None => {
                            if self.interactive_output || maybe_term_width.is_some() {
                                if style_components.plain() && maybe_term_width.is_none() {
                                    WrappingMode::NoWrapping(false)
                                } else {
                                    WrappingMode::Character
                                }
                            } else {
                                // We don't have the tty width when piping to another program.
                                // There's no point in wrapping when this is the case.
                                WrappingMode::NoWrapping(false)
                            }
                        }
                        _ => unreachable!("other values for --wrap are not allowed"),
                    }
                }
            },
            colored_output: self.matches.get_flag("force-colorization")
                || match self.matches.get_one::<String>("color").map(|s| s.as_str()) {
                    Some("always") => true,
                    Some("never") => false,
                    Some("auto") => !env_no_color() && self.interactive_output,
                    _ => unreachable!("other values for --color are not allowed"),
                },
            paging_mode,
            term_width: maybe_term_width.unwrap_or(Term::stdout().size().1 as usize),
            loop_through: !forces_decorated_output && !numbers_piped_output,
            tab_width: self
                .matches
                .get_one::<String>("tabs")
                .map(String::from)
                .and_then(|t| t.parse().ok())
                .unwrap_or(
                    if style_components.plain() && paging_mode == PagingMode::Never {
                        0
                    } else {
                        4
                    },
                ),
            strip_ansi: parse_strip_ansi_value(
                self.matches
                    .get_one::<String>("strip-ansi")
                    .map(|s| s.as_str()),
                "--strip-ansi",
            ),
            sanitize: match self
                .matches
                .get_one::<String>("sanitize")
                .map(|s| s.as_str())
            {
                Some("always") => true,
                // Piped output stays unchanged unless sanitizing is forced.
                Some("auto") => self.interactive_output,
                _ => false,
            },
            quiet_empty: self.matches.get_flag("quiet-empty"),
            unbuffered: self.matches.get_flag("unbuffered"),
            number_nonblank: self.matches.get_flag("number-nonblank")
                || self.number_nonblank_from_cli,
            theme: theme(self.theme_options()).to_string(),
            visible_lines: match self.matches.try_contains_id("diff").unwrap_or_default()
                && self.matches.get_flag("diff")
            {
                #[cfg(feature = "git")]
                true => VisibleLines::DiffContext(
                    self.matches
                        .get_one::<String>("diff-context")
                        .and_then(|t| t.parse().ok())
                        .unwrap_or(2),
                ),

                _ => VisibleLines::Ranges(
                    self.matches
                        .get_many::<String>("line-range")
                        .map(|vs| vs.map(|s| LineRange::from(s.as_str())).collect())
                        .transpose()?
                        .map(LineRanges::from)
                        .unwrap_or_default(),
                ),
            },
            style_components,
            syntax_mapping,
            pager: self.matches.get_one::<String>("pager").map(|s| s.as_str()),
            use_italic_text: self
                .matches
                .get_one::<String>("italic-text")
                .map(|s| s.as_str())
                == Some("always"),
            highlighted_lines: self
                .matches
                .get_many::<String>("highlight-line")
                .map(|ws| ws.map(|s| LineRange::from(s.as_str())).collect())
                .transpose()?
                .map(LineRanges::from)
                .map(HighlightedLineRanges)
                .unwrap_or_default(),
            use_custom_assets: !self.matches.get_flag("no-custom-assets"),
            #[cfg(feature = "lessopen")]
            use_lessopen: self.matches.get_flag("lessopen"),
            set_terminal_title: self.matches.get_flag("set-terminal-title"),
            squeeze_lines: if self.matches.get_flag("squeeze-blank") {
                Some(
                    self.matches
                        .get_one::<usize>("squeeze-limit")
                        .map(|limit| limit.to_owned())
                        .unwrap_or(1),
                )
            } else {
                None
            },
        })
    }

    pub fn inputs(&self) -> Result<Vec<Input<'_>>> {
        let filenames: Option<Vec<&Path>> = self
            .matches
            .get_many::<PathBuf>("file-name")
            .map(|vs| vs.map(|p| p.as_path()).collect::<Vec<_>>());

        let files: Option<Vec<&Path>> = self
            .matches
            .get_many::<PathBuf>("FILE")
            .map(|vs| vs.map(|p| p.as_path()).collect::<Vec<_>>());

        // verify equal length of file-names and input FILEs
        if filenames.is_some()
            && files.is_some()
            && filenames.as_ref().map(|v| v.len()) != files.as_ref().map(|v| v.len())
        {
            return Err("Must be one file name per input type.".into());
        }

        let mut filenames_or_none: Box<dyn Iterator<Item = Option<&Path>>> = match filenames {
            Some(filenames) => Box::new(filenames.into_iter().map(Some)),
            None => Box::new(std::iter::repeat(None)),
        };
        if files.is_none() {
            return Ok(vec![new_stdin_input(
                filenames_or_none.next().unwrap_or(None),
            )]);
        }
        let files_or_none: Box<dyn Iterator<Item = _>> = match files {
            Some(ref files) => Box::new(files.iter().map(|name| Some(*name))),
            None => Box::new(std::iter::repeat(None)),
        };

        let mut file_input = Vec::new();
        for (filepath, provided_name) in files_or_none.zip(filenames_or_none) {
            if let Some(filepath) = filepath {
                if filepath.to_str().unwrap_or_default() == "-" {
                    file_input.push(new_stdin_input(provided_name));
                } else {
                    file_input.push(new_file_input(filepath, provided_name));
                }
            }
        }
        Ok(file_input)
    }

    fn forced_style_components(&self) -> Option<StyleComponents> {
        // No components if `--decorations=never``.
        if self
            .matches
            .get_one::<String>("decorations")
            .map(|s| s.as_str())
            == Some("never")
        {
            return Some(StyleComponents(HashSet::new()));
        }

        // Only line numbers if `--number`.
        if self.matches.get_flag("number") {
            return Some(StyleComponents(HashSet::from([
                StyleComponent::LineNumbers,
            ])));
        }

        // Only line numbers for non-blank lines if `--number-nonblank`.
        if self.matches.get_flag("number-nonblank") || self.number_nonblank_from_cli {
            return Some(StyleComponents(HashSet::from([
                StyleComponent::LineNumbers,
            ])));
        }

        // With `--decorations=auto` (the default), decorations may only be shown when
        // stdout is an interactive terminal. `-n`/`-b` above and `--decorations=always`
        // (including `--force-colorization`, which implies it) are explicit exceptions.
        let decorations = self
            .matches
            .get_one::<String>("decorations")
            .map(|s| s.as_str());
        if !self.interactive_output
            && decorations != Some("always")
            && !self.matches.get_flag("force-colorization")
        {
            let mut components = HashSet::new();
            // When --diff is active, preserve change markers and snip separators
            // so that diff output remains visually useful.
            if self.matches.try_contains_id("diff").unwrap_or_default()
                && self.matches.get_flag("diff")
            {
                #[cfg(feature = "git")]
                components.insert(StyleComponent::Changes);
                components.insert(StyleComponent::Snip);
            }
            return Some(StyleComponents(components));
        }

        // Plain if `--plain` is specified at least once.
        if self.matches.get_count("plain") > 0 {
            let mut components = HashSet::from([StyleComponent::Plain]);
            // When --diff is active, preserve change markers and snip separators
            // so that diff output remains visually useful.
            if self.matches.try_contains_id("diff").unwrap_or_default()
                && self.matches.get_flag("diff")
            {
                #[cfg(feature = "git")]
                components.insert(StyleComponent::Changes);
                components.insert(StyleComponent::Snip);
            }
            return Some(StyleComponents(components));
        }

        // Default behavior.
        None
    }

    fn style_components(&self) -> Result<StyleComponents> {
        let matches = &self.matches;
        let mut styled_components = match self.forced_style_components() {
            Some(forced_components) => forced_components,

            // Parse the `--style` arguments and merge them.
            None if matches.contains_id("style") => {
                let lists = matches
                    .get_many::<String>("style")
                    .expect("styles present")
                    .map(|v| StyleComponentList::from_str(v))
                    .collect::<Result<Vec<StyleComponentList>>>()?;

                StyleComponentList::to_components(lists, self.interactive_output, true)
            }

            // Use the default.
            None => StyleComponents(HashSet::from_iter(
                StyleComponent::Default
                    .components(self.interactive_output)
                    .iter()
                    .cloned(),
            )),
        };

        // If `grid` is set, remove `rule` as it is a subset of `grid`, and print a warning.
        if styled_components.grid() && styled_components.0.remove(&StyleComponent::Rule) {
            bat_warning!("Style 'rule' is a subset of style 'grid', 'rule' will not be visible.");
        }

        // Auto-disable line numbers in unbuffered mode to avoid confusion with partial lines
        if self.matches.get_flag("unbuffered") {
            styled_components.0.remove(&StyleComponent::LineNumbers);
        }

        Ok(styled_components)
    }

    pub(crate) fn theme_options(&self) -> ThemeOptions {
        Self::theme_options_from_matches(&self.matches)
    }

    fn theme_options_from_matches(matches: &ArgMatches) -> ThemeOptions {
        let theme = matches
            .get_one::<String>("theme")
            .map(|t| ThemePreference::from_str(t).unwrap())
            .unwrap_or_default();
        let theme_dark = matches
            .get_one::<String>("theme-dark")
            .map(|t| ThemeName::from_str(t).unwrap());
        let theme_light = matches
            .get_one::<String>("theme-light")
            .map(|t| ThemeName::from_str(t).unwrap());
        ThemeOptions {
            theme,
            theme_dark,
            theme_light,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn paging_mode_for(args: &[&str], interactive_output: bool) -> PagingMode {
        let matches = clap_app::build_app(interactive_output).get_matches_from(args);
        App::paging_mode_from_matches(&matches, interactive_output, &[])
    }

    #[test]
    fn paging_mode_for_help_respects_interactive_output_and_flags() {
        assert_eq!(
            paging_mode_for(&["bat", "--help"], false),
            PagingMode::Never
        );
        assert_eq!(
            paging_mode_for(&["bat", "--help"], true),
            PagingMode::QuitIfOneScreen
        );
        assert_eq!(
            paging_mode_for(&["bat", "--help", "--paging=always"], false),
            PagingMode::Always
        );
        assert_eq!(
            paging_mode_for(&["bat", "--help", "--paging=always"], true),
            PagingMode::Always
        );
        assert_eq!(
            paging_mode_for(&["bat", "--help", "--paging=never"], true),
            PagingMode::Never
        );
        assert_eq!(
            paging_mode_for(&["bat", "--help", "--no-paging"], true),
            PagingMode::Never
        );
        assert_eq!(
            paging_mode_for(&["bat", "--help", "-pp"], true),
            PagingMode::Never
        );
        assert_eq!(
            paging_mode_for(&["bat", "--paging=always", "-pp", "--help"], false),
            PagingMode::Never
        );
        assert_eq!(
            paging_mode_for(&["bat", "-pp", "--paging=always", "--help"], false),
            PagingMode::Always
        );
    }
}
