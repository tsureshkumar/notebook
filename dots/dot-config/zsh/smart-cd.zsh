# Smart directory movement with zoxide + fzf (+ fd/tree previews)
# Sourced by dot-oh-my-zshrc (and can also be sourced from ~/.zshrc).

# Skip cleanly in non-interactive shells or when required tools are missing.
[[ -o interactive ]] || return 0

# Choose the best available directory preview command.
if command -v eza >/dev/null 2>&1; then
  __smart_cd_preview='eza --tree --level=2 --color=always --icons=auto --'
elif command -v tree >/dev/null 2>&1; then
  __smart_cd_preview='tree -C -L 2 --'
else
  __smart_cd_preview='ls -la --'
fi

# -----------------------------------------------------------------------------
# fzf setup
# -----------------------------------------------------------------------------
if command -v fzf >/dev/null 2>&1; then
  # Load fzf keybindings (Ctrl-T, Ctrl-R, Alt-C) and completions if available.
  # Guard avoids re-sourcing if already loaded elsewhere.
  if (( ! $+widgets[fzf-cd-widget] )); then
    source <(fzf --zsh)
  fi

  if command -v fd >/dev/null 2>&1; then
    export FZF_ALT_C_COMMAND='fd --type d --hidden --follow --exclude .git'
  fi

  export FZF_ALT_C_OPTS="--height=45% --layout=reverse --border --cycle \
    --preview '${__smart_cd_preview} {}' \
    --preview-window=right:45%:wrap \
    --bind='ctrl-/:toggle-preview'"
fi

# -----------------------------------------------------------------------------
# zoxide setup
# -----------------------------------------------------------------------------
if command -v zoxide >/dev/null 2>&1; then
  # Note: zoxide passes "<score> <path>" lines to fzf, so preview uses {2..}.
  export _ZO_FZF_OPTS="--height=45% --layout=reverse --border --cycle \
    --select-1 --exit-0 --tiebreak=index \
    --header='zoxide (Enter: cd, Ctrl-/: preview)' \
    --preview '${__smart_cd_preview} {2..}' \
    --preview-window=right:45%:wrap \
    --bind='ctrl-/:toggle-preview'"

  # Use `eval "$(zoxide init zsh --cmd cd)"` instead if you want to replace `cd`.
  eval "$(zoxide init zsh)"

  # Alt-Z: interactive zoxide jump widget.
  if [[ -o zle ]]; then
    function __smart_cd_zi_widget() {
      local result
      result="$(command zoxide query --interactive -- 2>/dev/null)" || {
        zle reset-prompt
        return 0
      }
      if [[ -n "$result" ]]; then
        builtin cd -- "$result" || return
        zle reset-prompt
      fi
    }
    zle -N __smart_cd_zi_widget
    bindkey '^[z' __smart_cd_zi_widget
  fi
fi

# -----------------------------------------------------------------------------
# Extra smart directory helpers
# -----------------------------------------------------------------------------

# zd [query]: fuzzy-jump into a subdirectory under $PWD.
function zd() {
  if ! command -v fzf >/dev/null 2>&1; then
    print -u2 'zd: fzf is required'
    return 1
  fi

  local dir
  if command -v fd >/dev/null 2>&1; then
    dir="$(fd --type d --hidden --follow --exclude .git 2>/dev/null \
      | fzf --query="${1:-}" --height=45% --layout=reverse --border --cycle \
            --select-1 --exit-0 \
            --header='Subdirectories (Enter: cd, Ctrl-/: preview)' \
            --preview "${__smart_cd_preview} {}" \
            --preview-window=right:45%:wrap \
            --bind='ctrl-/:toggle-preview')"
  else
    dir="$(find . -path '*/.git' -prune -o -type d -print 2>/dev/null \
      | fzf --query="${1:-}" --height=45% --layout=reverse --border --cycle \
            --select-1 --exit-0 \
            --header='Subdirectories (Enter: cd, Ctrl-/: preview)' \
            --preview "${__smart_cd_preview} {}" \
            --preview-window=right:45%:wrap \
            --bind='ctrl-/:toggle-preview')"
  fi

  [[ -n "$dir" ]] && builtin cd -- "$dir"
}

# zp: fuzzy-jump up to any parent directory.
function zp() {
  if ! command -v fzf >/dev/null 2>&1; then
    print -u2 'zp: fzf is required'
    return 1
  fi

  local cur="$PWD"
  local -a parents
  while [[ "$cur" != "/" ]]; do
    cur="${cur:h}"
    parents+=("$cur")
  done

  (( ${#parents[@]} == 0 )) && return 0

  local dir
  dir="$(print -l "${parents[@]}" \
    | fzf --query="${1:-}" --height=40% --layout=reverse --border --cycle \
          --exit-0 \
          --header='Parent directories (Enter: cd, Ctrl-/: preview)' \
          --preview "${__smart_cd_preview} {}" \
          --preview-window=right:45%:wrap \
          --bind='ctrl-/:toggle-preview')"

  [[ -n "$dir" ]] && builtin cd -- "$dir"
}

# zr: jump to the root of the current git repository.
function zr() {
  local root
  root="$(git rev-parse --show-toplevel 2>/dev/null)" || {
    print -u2 'zr: not inside a git repository'
    return 1
  }
  builtin cd -- "$root"
}

# zh / zhelp: print quick reference for smart directory commands and shortcuts.
function zh() {
  cat <<'EOF'
Smart Directory Navigation (zoxide + fzf)

Commands:
  z <query>    Jump to best matching frecency directory (zoxide)
  z -          Jump back to previous directory
  zi [query]   Interactive frecency jump with fzf preview
  zd [query]   Fuzzy-jump into a subdirectory under $PWD (fd + fzf)
  zp [query]   Fuzzy-jump up to a parent directory (fzf)
  zr           Jump to the root of the current git repository
  zh / zhelp   Show this help

Keybindings:
  Alt-Z        Interactive zoxide jump from any prompt
  Alt-C        fzf subdirectory jump (cd)
  Ctrl-/       Toggle directory preview inside fzf
  Ctrl-T       fzf file finder
  Ctrl-R       fzf command history search
EOF
}
alias zhelp='zh'
