#!/usr/bin/env zsh

# Pre-append manually set paths to the path variable
path=($user_path $path)

_zsh_cache="$HOME/.cache/zsh"
if ! [ -d "$_zsh_cache" ]; then
    echo "Initializing zsh cache"
    mkdir -p "$_zsh_cache"
fi

_zsh_comp_dump="$_zsh_cache/zcompdump-$HOST"

# Registered completions
#
# Each entry should be a string of the form:
#
#	<cmd>:<completion generation command>
#
# Running <completion generation command> must emit the completion file for <cmd> to
# stdout.
completions_sources=(
    "pulumi:pulumi gen-completion zsh"
    "rustup:rustup completions zsh"
    "cargo:rustup completions zsh cargo"
    "rg:curl \"https://raw.githubusercontent.com/BurntSushi/ripgrep/master/complete/_rg\""
    "eza:curl \"https://raw.githubusercontent.com/eza-community/eza/main/completions/zsh/_eza\""
    "go:curl \"https://raw.githubusercontent.com/zsh-users/zsh-completions/master/src/_golang\""
    "jj:jj util completion zsh"
    "mise:mise completions zsh"
)

# The directory where completions are stored.
_completions_dir="$_zsh_cache/completions"

# The path where <cmd> should store it's completions file.
_completions_file () {
    echo "$_completions_dir/_$1"
}

# Run $1 on each <command> <generate> pair registered.
_completions_foreach () {
    for completion in $completions_sources; do
        command="$(echo "$completion" | cut -d':' -f 1)"
        gen="$(echo "$completion"     | cut -d':' -f 2-)"
        "$1" "$command" "$gen"
    done
}

_completions_regen () {
    if exe_exists "$1"; then
        echo "$1:@$2 @> $(_completions_file "$1")"
        eval "$2" > "$(_completions_file "$1")"
    else
        echo "$command@not found"
    fi
}

completions_regenerate () {
    rm -rf "$_completions_dir"
    rm "$_zsh_comp_dump"
    mkdir -p "$_completions_dir"
    echo "Rebuilding completions"
    _completions_foreach _completions_regen | column -t -s "@"
    autoload -Uz compinit && compinit -i -d "$_zsh_comp_dump"
}

_completions_ensure () {
    if exe_exists "$1" && ! [ -f "$(_completions_file "$1")" ]; then
       echo "$1:@$2 @> $(_completions_file "$1")"
       eval "$2" > "$(_completions_file "$1")"
    fi
}

completions_ensure () {
    mkdir -p "$_completions_dir" # ensure directory exists
    _completions_foreach _completions_ensure | column -t -s "@"
    autoload -Uz compinit && compinit -i -d "$_zsh_comp_dump"
}

fpath=($HOME/.cache/zsh/completions $fpath)
completions_ensure

# aws-login is responsible for dumping valid, non-production AWS credentials into the environment.
#
# Previously, I combined the aws CLI with https://github.com/jaxxstorm/aws-sso-creds to
# get credentials:
#
#     alias aws-login='aws sso login --profile=dev-sandbox && eval $(aws-sso-creds export -p dev-sandbox)'
#
# With the introduction of `pulumi env`, we can make this simpler:
alias aws-login='eval $(pulumi env open -f shell pulumi/providers.aws)'

if exe_exists eza; then
    alias ls='eza --long --classify=always'
else
    alias ls='ls -lF'
fi

alias cl='clear; ls'

if exe_exists pulumi; then
    alias pu=pulumi
    # To be read as:
    #
    # Review stack: run ...
    alias rs:run="pulumi env run pulumi/iwahbe/iwahbe-review-stack-for-pulumi --interactive -- "
    function rs:api {
        local method="GET"
        local endpoint="$1"
        local data=""
        shift

        # Parse remaining args for -X flag
        while [[ $# -gt 0 ]]; do
            case $1 in
                -X) method="$2"; shift 2 ;;
                *) data="$1"; shift ;;
            esac
        done

        local backend_url
        local access_token
        backend_url=$(pulumi env get pulumi/iwahbe/dev-stack review_stack.backend_url --value json | jq --raw-output)/api
        access_token=$(pulumi env get pulumi/iwahbe/dev-stack review_stack.user_access_token --value json | jq --raw-output)
        echo "Authenticed $method on ${backend_url}/$endpoint" >&2
        /opt/homebrew/Cellar/curl/8.12.1/bin/curl \
            -X "$method" \
            -H "Accept: application/vnd.pulumi+8" \
            -H "Authorization: token $access_token" \
            ${data:+--data} ${data:+"$data"} \
            -L "${backend_url}/$endpoint"
    }
fi

if exe_exists terraform; then
    alias tf=terraform
fi

if exe_exists gmake; then
    alias make=gmake
fi

if exe_exists zoxide; then
   eval "$(zoxide init zsh --cmd c)"
fi

if exe_exists starship; then
    eval "$(starship init zsh)"
fi

if exe_exists git-spice; then
    alias gs=git-spice
fi

if exe_exists atuin; then
    # Note: This generates the config file ($HOME/.config/atuin/config.toml) when
    # run. AFAIK, this behavior cannot be ignored. I have opened
    # https://github.com/atuinsh/atuin/issues/1180 to track.
    eval "$(atuin init --disable-up-arrow zsh)"
fi

if exe_exists mise; then
    eval "$(mise activate zsh)"
fi

if exe_exists claude; then
    alias bclaude='git pd && claude'
fi

# bar - BuildAndRun
#
# $1 should be the path of the binary you want to have built, then ran. Remaining args
# will be passed to the binary.
function bar {
    if (( $# < 1 )); then
        print -u2 "usage: bar <binary> [args...]"
        return 1
    fi
    # The binary does not have to exist before the build, so do not resolve the path on
    # disk.
    local bin=${1:a} dir=${1:a:h}
    while [[ ! -f $dir/Makefile ]]; do
        if [[ $dir == / ]]; then
            print -u2 "bar: no enclosing Makefile for $bin"
            return 1
        fi
        dir=${dir:h}
    done
    make -C "$dir" "${bin#"${dir%/}"/}" && $bin "${@:2}"
}

# Terminal side configuration for libvterm.
if [[ -v EMACS_SOCKET_NAME ]]; then
    # When we are inside Emacs, we don't want to open Emacs again, since it is hard to
    # exit the inner Emacs without quitting the terminal emulator or the outer Emacs
    # instance.
    #
    # To solve this, we redirect the two most common ways I open Emacs:
    #
    # Opening Emacs directly in the shell:
    #
    #	$ emacs file.txt
    #
    alias emacs='emacsclient --quiet' # Avoid recursive Emacs.
    # Opening Emacs via $EDITOR:
    #
    #	$ git commit
    #
    export EDITOR='emacsclient --quiet'
fi

# This needs to run after `starship init zsh` to work, since starship overwrites $PROMPT,
# and this works by appending to it.
if [[ "$INSIDE_EMACS" = 'vterm' ]]; then
    local src="${EMACS_VTERM_PATH}etc/emacs-vterm-zsh.sh"
    if [[ -f "$src" ]]; then
        source "$src"
    else
        echo "Could not find vterm fish file to source: $src"
    fi
fi

# This needs to run after `starship init zsh` to work, since starship overwrites $PROMPT,
# and this works by appending to it.
if [[ -n "$EAT_SHELL_INTEGRATION_DIR" ]]; then
    source "$EAT_SHELL_INTEGRATION_DIR/zsh"
fi

# Setting TERM gets this working with ghostty.
alias ec='TERM=xterm-256color emacsclient --no-window-system'

# `claudes.el' (in ~/.emacs.d/lisp) exports CLAUDE_HOOKS_JSON inside
# eat buffers so it can track every Claude Code session run there.
# Forward the JSON to `claude' via process substitution so the hooks
# fire without writing anything to ~/.claude/settings.json. Existing
# user-level hooks still fire -- Claude merges both sets.
if [[ -n "$CLAUDE_HOOKS_JSON" ]]; then
    claude() {
        command claude --settings "$CLAUDE_HOOKS_JSON" "$@"
    }
fi

# Setup syntax highlighting for zsh.
local highlighting="$_zsh_cache/zsh-syntax-highlighting"
if ! [[ -d "$highlighting" ]]; then
    echo "Cloning zsh syntax highlighting into $highlighting"
    git clone 'https://github.com/zsh-users/zsh-syntax-highlighting.git' "$highlighting"
fi
source "$highlighting/zsh-syntax-highlighting.zsh"

# add Pulumi to the PATH
export PATH=$PATH:/Users/ianwahbe/.pulumi/bin

# bun completions
[ -s "/Users/ianwahbe/.bun/_bun" ] && source "/Users/ianwahbe/.bun/_bun"

# bun
export BUN_INSTALL="$HOME/.bun"
export PATH="$BUN_INSTALL/bin:$PATH"
