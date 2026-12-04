# ============================================================================
# Settings for the laptop "42" only. Sourced at the end of .zshenv when
# $HOST is 42. Stow does not link this folder (see .stow-local-ignore).
# ============================================================================

# --- Editors ---
export EDITOR='zeditor'
export VISUAL='zeditor'
export ALTERNATE_EDITOR='nvim'

# --- PATH: ROCm and the pi agent ---
path=(
  $HOME/.pi/agent/bin
  $HOME/opt/rocm/bin
  $path
)
export LD_LIBRARY_PATH="${LD_LIBRARY_PATH:+${LD_LIBRARY_PATH}:}/opt/rocm/lib:/opt/rocm/lib64"

# --- SSH auth (Bitwarden agent) ---
export SSH_AUTH_SOCK="$HOME/.bitwarden-ssh-agent.sock"
