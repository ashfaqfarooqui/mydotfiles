# ============================================================================
# .zshenv — environment variables for ALL zsh processes
# (interactive, non-interactive, login, scripts)
#
# Sourced first by zsh from $HOME/.zshenv (ZDOTDIR defaults to $HOME).
# Setting ZDOTDIR here redirects all subsequent config files
# (.zshrc, .zprofile, etc.) to the zsh/ folder of this repo, wherever the
# repo is cloned.
# ============================================================================

# Tell zsh where its config lives (must be set here, before any other file).
# %x is the file that zsh is sourcing now (the ~/.zshenv link); :A resolves the
# link; :h removes the file name. Source: zsh manual, "Prompt Expansion" (%x)
# and "Modifiers" (A, h).
export ZDOTDIR=${${(%):-%x}:A:h}
# The root of the repo
export DOTFILES=${ZDOTDIR:h}

# --- XDG Base Directories ---
export XDG_CONFIG_HOME="${XDG_CONFIG_HOME:-$HOME/.config}"
export XDG_CACHE_HOME="${XDG_CACHE_HOME:-$HOME/.cache}"
export XDG_DATA_HOME="${XDG_DATA_HOME:-$HOME/.local/share}"
export XDG_STATE_HOME="${XDG_STATE_HOME:-$HOME/.local/state}"

# --- Editors ---
# Default: nvim if it exists, else vi. A file in hosts/ can override these.
if (( $+commands[nvim] )); then
  export EDITOR='nvim'
else
  export EDITOR='vi'
fi
export VISUAL="$EDITOR"

# --- GPG (needed by scripts and git commits, not just interactive shells) ---
export GPG_TTY=$(tty)

# --- PATH ---
# typeset -U prevents duplicate entries across nested shells / re-sources
typeset -U path
path=(
  $HOME/.tmuxifier/bin
  $path
)

# --- Toolchain env files ---
# The single place that loads these (there is no ~/.profile). The guard
# skips them in nested shells, which inherit PATH.
[[ -z "$CARGO_ENV_LOADED" && -r "$HOME/.cargo/env" ]]     && . "$HOME/.cargo/env"     && export CARGO_ENV_LOADED=1
[[ -z "$LOCAL_BIN_LOADED" && -r "$HOME/.local/bin/env" ]] && . "$HOME/.local/bin/env" && export LOCAL_BIN_LOADED=1

# NetBird from the AUR package runs as netbird@main.service with its socket at
# /var/run/netbird/main.sock; the CLI default is /var/run/netbird.sock. The CLI reads
# each flag from NB_<FLAG> (client/cmd/root.go, SetFlagsFromEnvVars, v0.84.1).
[[ -S /var/run/netbird/main.sock ]] && export NB_DAEMON_ADDR=unix:///var/run/netbird/main.sock

# --- Settings for one machine only ---
# hosts/<hostname>.zsh holds what only that machine needs (zsh/hosts/42.zsh).
# $HOST is the host name (zsh manual, "Parameters Set By The Shell").
[[ -r "$ZDOTDIR/hosts/$HOST.zsh" ]] && . "$ZDOTDIR/hosts/$HOST.zsh"
