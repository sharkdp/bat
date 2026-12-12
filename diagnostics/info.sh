#!/usr/bin/env bash
_modules=('system' 'bat' 'bat_config' 'bat_wrapper' 'bat_wrapper_function' 'tool')
_modules_consented=()

set -o pipefail

export LC_ALL=C
export LANG=C

BAT="bat"
if ! command -v bat &>/dev/null; then
	if command -v batcat &> /dev/null; then
		BAT="batcat"
	else
		tput setaf 1
		printf "%s\n%s\n" \
			"Unable to find a bat executable on your PATH." \
			"Please ensure that 'bat' exists and is not named something else."
		tput sgr0
		exit 1
	fi
fi

# -----------------------------------------------------------------------------
# Helpers:
# -----------------------------------------------------------------------------

_print_command() {
	printf '\n**$' 1>&2
	printf ' %s' "$@" 1>&2
	printf '**\n' 1>&2
}

_out() {
	_print_command "$@"
	"$@" 2>&1 | sed 's/$/  /'
}

_out_fence() {
	_print_command "$@"
	printf '```\n' 1>&2
	"$@" 2>&1
	printf '```\n' 1>&2
}

_tput() {
	tput "$@" 1>&2 2> /dev/null
}

_detect_wrapper_script() {
	local cmd="$1"
	local path
	path="$(command -v "${cmd}")"
	if [[ -n "$path" ]] && file "$path" | grep "text executable" &> /dev/null; then
		_out_fence cat "$path"
		return
	fi
	printf "\nNo wrapper script for '%s'.\n" "${cmd}"
}

_detect_wrapper_function() {
	local cmd="$1"
	case "$("$SHELL" --version | head -n 1)" in
		*fish*)
			if "$SHELL" --login -i -c "type ${cmd}" 2>&1 | grep 'function' &> /dev/null; then
				_out_fence "$SHELL" --login -i -c "functions ${cmd}"
				return
			fi ;;
		*bash* | *zsh*)
			local type
			type="$("$SHELL" --login -i -c "type ${cmd}" 2>&1)"
			if grep 'function' <<< "$type" &> /dev/null; then
				_out_fence "$SHELL" --login -i -c "declare -f ${cmd}"
				return
			elif grep 'alias' <<< "$type" &> /dev/null; then
				_out_fence "$SHELL" --login -i -c "type ${cmd}"
				return
			fi ;;
		*)
			echo "Unable to determine if a wrapper function for '${cmd}' is set."
			return ;;
	esac
	printf "\nNo wrapper function for '%s'.\n" "${cmd}"
}

# -----------------------------------------------------------------------------
# Modules:
# -----------------------------------------------------------------------------

_print_module_preview() {
	local desc cmds
	case "$1" in
		system)
			desc=" - Operating system name.
 - Operating system version."
			cmds="uname -srm
sw_vers (if installed)
lsb_release -a (if installed)" ;;
		bat)
			desc=" - Version information for 'bat'.
 - Custom syntaxes and themes for 'bat'."
			cmds="${BAT} --version
env | grep '^BAT_\\|^PAGER='
${BAT} --cache-dir
${BAT} --list-languages (if custom syntax cache exists)
${BAT} --list-themes (if custom theme cache exists)" ;;
		bat_config)
			desc=" - The environment variables used by 'bat'.
 - The 'bat' configuration file."
			cmds="cat \"\$(${BAT} --config-file)\" (if config file exists)" ;;
		bat_wrapper)
			desc=" - Any wrapper script used by 'bat'."
			cmds="file \"\$(command -v ${BAT})\"
cat \"\$(command -v ${BAT})\" (if text executable)" ;;
		bat_wrapper_function)
			desc=" - The wrapper function surrounding 'bat' (if applicable)."
			cmds="\"\$SHELL\" --login -i -c \"type bat\" (and cat)
\"\$SHELL\" --login -i -c \"functions / declare -f <command>\" (if defined)" ;;
		tool)
			desc=" - Version information for 'less'."
			cmds="less --version | head -n1" ;;
	esac

	_tput setaf 3
	printf "The following data will be collected:\n" 1>&2
	_tput sgr0
	printf "%s\n" "$desc" 1>&2

	_tput setaf 3
	printf "\nThe following commands will be run:\n" 1>&2
	_tput sgr0
	printf "%s\n" "$cmds" 1>&2
}

_ask_module() {
	_tput clear
	_tput cup 0 0

	cat 1>&2 << EOF
--------------------------------------------------------------------------------
This script runs some harmless commands to collect information about your
system and bat configuration. It will give you a small preview of the commands
that will be run, and ask consent before running them. Once completed, it will
output a small report that you can review and copy into the issue description.
--------------------------------------------------------------------------------
EOF

	_print_module_preview "$1"

	# Prompt
	printf "\n" 1>&2
	local response
	while true; do
		_tput cup "$(($( tput lines || echo 22) - 2))"
		_tput el
		read -er -p "Collect ${1//_/ } data? [Y/n] " response
		case "$response" in
			Y | y | yes | '') return 0 ;;
			N | n | no) return 1 ;;
			*) continue ;;
		esac
	done
}

_run_module() {
	local module="$1"
	printf "%s\n%s\n" "$module" "$(printf "%${#module}s" | tr ' ' '-')"
	case "$module" in
		system)
			_out uname -srm
			if command -v "sw_vers" &> /dev/null; then _out sw_vers; fi
			if command -v "lsb_release" &> /dev/null; then _out lsb_release -a; fi ;;
		bat)
			_out "$BAT" --version
			_out env | grep '^BAT_\|^PAGER='

			local cache_dir
			cache_dir="$("$BAT" --cache-dir)"
			if [[ -f "${cache_dir}/syntaxes.bin" ]]; then
				_print_command "$BAT" "--list-languages"
				echo "Found custom syntax set."
			fi
			if [[ -f "${cache_dir}/themes.bin" ]]; then
				_print_command "$BAT" "--list-themes"
				echo "Found custom theme set."
			fi ;;
		bat_config)
			local config_file
			config_file="$("$BAT" --config-file)"
			if [[ -f "$config_file" ]]; then
				_out_fence cat "$config_file"
			fi ;;
		bat_wrapper)
			_detect_wrapper_script bat
			if [[ "$BAT" != "bat" ]]; then
				_detect_wrapper_script "$BAT"
			fi ;;
		bat_wrapper_function)
			_detect_wrapper_function bat
			_detect_wrapper_function cat
			if [[ "$BAT" != "bat" ]]; then
				_detect_wrapper_function "$BAT"
			fi ;;
		tool)
			_out less --version | head -n1 ;;
	esac
}

# -----------------------------------------------------------------------------
# Functions:
# -----------------------------------------------------------------------------

# Tell the user if their executable isn't named "bat".
if [[ "$BAT" != "bat" ]] && [[ "$1" != '-y' ]]; then
	trap '_tput rmcup; exit 1' INT
	_tput smcup
	_tput clear
	_tput cup 0 0
	_tput setaf 1
	printf "The %s executable on your system is named '%s'.\n%s\n" "bat" "$BAT" \
		"If your issue is related to installation, please check that this isn't the issue."
	_tput sgr0
	printf "Press any key to continue...\n"
	read -rsn1
	_tput rmcup
fi

# Ask for consent.
if [[ "$1" == '-y' ]]; then
	_modules_consented=("${_modules[@]}")
else
	trap '_tput rmcup; exit 1' INT
	_tput smcup
	for _module in "${_modules[@]}"; do
		if _ask_module "$_module"; then
			_modules_consented+=("$_module")
		fi
	done
	_tput rmcup
fi

# Collect information.
for _module in "${_modules_consented[@]}"; do
	_run_module "$_module" 2>&1
	printf "\n"
done
