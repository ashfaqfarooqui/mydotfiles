# ============================================================================
# Prompt & lazy-loaded tools
# ============================================================================

# --- Zoxide (smart cd) — lazy-loaded on first use ---
if (( $+commands[zoxide] )); then
  z() {
    unfunction z
    eval "$(zoxide init zsh)"
    z "$@"
  }
fi

# --- Tmuxifier — lazy-loaded on first use ---
tmuxifier() {
  unfunction tmuxifier
  eval "$(tmuxifier init -)"
  tmuxifier "$@"
}

# --- Starship prompt (fast enough to load eagerly) ---
(( $+commands[starship] )) && eval "$(starship init zsh)"
