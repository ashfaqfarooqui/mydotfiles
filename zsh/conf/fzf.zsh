# ============================================================================
# FZF — config only
# Shell integration (eval "$(fzf --zsh)") is in plugins.zsh so that
# atuin can overwrite Ctrl-R after fzf registers it.
# ============================================================================

# --- Colors + multi-select (Catppuccin Mocha, static) ---
source "$ZDOTDIR/conf/fzf-theme.zsh"

# --- Previews ---
# Reusable preview: eza tree for dirs, bat for files
# Falls back to ls and head when eza or bat is missing (_bat_cmd is set in aliases.zsh).
if (( $+commands[eza] )); then
  _fzf_dir_preview='eza --tree --color=always {} | head -200'
else
  _fzf_dir_preview='ls -la {}'
fi
if [[ -n $_bat_cmd ]]; then
  _fzf_file_preview="$_bat_cmd -n --color=always --line-range :500 {}"
else
  _fzf_file_preview='head -n 500 {}'
fi
show_file_or_dir_preview="if [ -d {} ]; then $_fzf_dir_preview; else $_fzf_file_preview; fi"

export FZF_CTRL_T_OPTS="--preview '$show_file_or_dir_preview'"
export FZF_ALT_C_OPTS="--preview '$_fzf_dir_preview'"

# --- Context-aware completion previews ---
_fzf_comprun() {
  local command=$1
  shift

  case "$command" in
    cd)           fzf --preview "$_fzf_dir_preview"                       "$@" ;;
    export|unset) fzf --preview "eval 'echo \${}'"                         "$@" ;;
    ssh)          fzf --preview 'dig {}'                                    "$@" ;;
    *)            fzf --preview "$show_file_or_dir_preview"                 "$@" ;;
  esac
}
