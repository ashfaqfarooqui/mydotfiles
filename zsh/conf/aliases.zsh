# ============================================================================
# Aliases
# ============================================================================

# --- Navigation ---
alias ..='cd ..'
alias ...='cd ../..'
alias ....='cd ../../..'
# cd goes through zoxide only if zoxide exists (the z function is in prompt.zsh)
(( $+commands[zoxide] )) && alias cd='z'

# --- Editors ---
if (( $+commands[nvim] )); then
  alias v='nvim'
  alias vim='nvim'
  alias vi='nvim'
  alias nvim-kickstart='NVIM_APPNAME="nvim-kickstart" nvim'
  alias nvim-personal='NVIM_APPNAME="nvim-personal" nvim'
  alias nvim-next='NVIM_APPNAME="nvim-next" nvim'
fi
alias e='emacsclient -c -a emacs'
alias et='emacsclient -t'
(( $+commands[zeditor] )) && alias zed='zeditor'
alias zshconfig="$EDITOR $ZDOTDIR/.zshrc"

# --- Git ---
(( $+commands[lazygit] )) && alias lg='lazygit'

# --- SSH ---
(( $+commands[kitten] )) && alias s='kitten ssh'

# --- Music ---
(( $+commands[cliamp] )) && alias music='cliamp'

# --- File finder ---
# bat is called batcat on Debian and Ubuntu
if (( $+commands[bat] )); then
  _bat_cmd=bat
elif (( $+commands[batcat] )); then
  _bat_cmd=batcat
else
  _bat_cmd=
fi
if (( $+commands[fzf] )); then
  if [[ -n $_bat_cmd ]]; then
    alias ff="fzf --preview \"$_bat_cmd --style=numbers --color=always {}\""
  else
    alias ff='fzf --preview "head -n 500 {}"'
  fi
fi

# --- File listing (eza) ---
# Base flags shared by most aliases: dirs first, icons, git status, colour scale
if (( $+commands[eza] )); then
  _eza_base='eza --group-directories-first --icons --git'

  alias ls="$_eza_base -lh"                          # long, no hidden
  alias l="$_eza_base -lah"                          # long, with hidden
  alias lsa="$_eza_base -lah"                        # same as l (muscle memory)
  alias ll="$_eza_base -lah --header"                # long + column headers
  alias la="$_eza_base -a"                           # short listing, with hidden
  alias lD="$_eza_base -lhD"                         # directories only
  alias lS="$_eza_base -lah --sort=size"             # sort by size
  alias lm="$_eza_base -lah --sort=modified"         # sort by modified time
  alias ldot="$_eza_base -lhd .*"                    # dotfiles only
  alias lt="$_eza_base --tree --level=2 --long"      # tree (2 levels)
  alias lta="$_eza_base --tree --level=2 --long -a"  # tree + hidden
  alias tree="$_eza_base --tree"                     # full tree (no depth limit)
fi

# --- Modern CLI replacements ---
[[ -n $_bat_cmd ]] && alias cat="$_bat_cmd"
(( $+commands[dust] )) && alias du='dust'
if (( $+commands[btm] )); then
  alias htop='btm'
  alias bottom='btm'
fi
(( $+commands[duf] )) && alias df='duf'
(( $+commands[procs] )) && alias proc='procs'

# --- Extract shortcut (plugin provides `extract`, we alias x) ---
alias x='extract'

# --- Trash-CLI (safer rm) ---
# rm trashes files, except under RAM-backed dirs (/tmp, /dev/shm,
# $XDG_RUNTIME_DIR): trash there lands in <mount>/.Trash-$UID, still in RAM.
# Without trash-put, rm stays the normal rm.
if (( $+commands[trash-put] )); then
  unalias rm 2>/dev/null
  rm() {
    local -a opts tmp keep
    local a p ram_re="^(/tmp|/dev/shm${XDG_RUNTIME_DIR:+|$XDG_RUNTIME_DIR})/"
    local endopts=0
    for a in "$@"; do
      if (( ! endopts )) && [[ $a == -- ]]; then endopts=1; continue; fi
      if (( ! endopts )) && [[ $a == -* ]]; then opts+=("$a"); continue; fi
      p=${a:a}   # absolute path, symlinks not resolved (rm removes the link)
      if [[ $p =~ $ram_re ]]; then tmp+=("$a"); else keep+=("$a"); fi
    done
    local rc=0
    (( ${#tmp} ))  && { command rm -r "${opts[@]}" -- "${tmp[@]}" || rc=$?; }
    (( ${#keep} )) && { trash-put "${opts[@]}" -- "${keep[@]}" || rc=$?; }
    return rc
  }
  alias tp='trash-put'
  alias trash='trash-put'
  alias tl='trash-list'
  alias trashlist='trash-list'
  alias trr='trash-restore'   # not `tr`: that shadows coreutils tr in pipes
  alias trashrestore='trash-restore'
  alias te='trash-empty'
  alias trashempty='trash-empty'
fi
alias rmdirect='command rm -i'  # escape hatch for real deletion

# --- yay (Arch AUR helper) ---
if (( $+commands[yay] )); then
  alias yaconf='yay -Pg'
  alias yaclean='yay -Sc'
  alias yaclr='yay -Scc'
  alias yaupg='yay -Syu'
  alias yasu='yay -Syu --noconfirm'
  alias yain='yay -S'
  alias yains='yay -U'
  alias yare='yay -R'
  alias yarem='yay -Rns'
  alias yarep='yay -Si'
  alias yareps='yay -Ss'
  alias yaloc='yay -Qi'
  alias yalocs='yay -Qs'
  alias yalst='yay -Qe'
  alias yaorph='yay -Qtd'
  alias yainsd='yay -S --asdeps'
  alias yamir='yay -Syy'
  alias yaupd='yay -Sy'
fi

# --- yazi: `y` changes the shell's directory on quit (q); Q quits without cd ---
if (( $+commands[yazi] )); then
  function y() {
    local tmp cwd; tmp="$(mktemp -t "yazi-cwd.XXXXXX")"
    command yazi "$@" --cwd-file="$tmp"
    IFS= read -r -d '' cwd < "$tmp"
    [ "$cwd" != "$PWD" ] && [ -d "$cwd" ] && builtin cd -- "$cwd" || builtin true
    command rm -f -- "$tmp"
  }
fi
