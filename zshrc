# prompt
PROMPT='[%n@%m %1~]%# '

# history
HISTFILE=~/.zsh_history
SAVEHIST=10000
HISTSIZE=10000
setopt HIST_FIND_NO_DUPS     # Do not display a line previously found.
setopt HIST_IGNORE_ALL_DUPS  # Remove duplicate commands from history
setopt HIST_IGNORE_SPACE     # Don't save commands starting with space
setopt HIST_REDUCE_BLANKS    # Remove superfluous blanks before recording entry.
setopt HIST_SAVE_NO_DUPS     # Don't write duplicate entries in the history file.
setopt SHARE_HISTORY         # Write immediately and share history between sessions

# editor
export EDITOR="emacsclient"

# colors
# fall back when the terminal is unknown here, e.g. xterm-ghostty over ssh
if ! infocmp "$TERM" > /dev/null 2>&1; then
    export TERM=xterm-256color
fi
if ls --color > /dev/null 2>&1; then
    # GNU ls (Linux)
    alias ls='ls --color=auto'
else
    # BSD ls (macOS)
    alias ls='ls -G'
fi
export CLICOLOR=1

# kbd
bindkey -e  # emacs keybindings

# completion
autoload -Uz compinit
compinit

if [[ "${INSIDE_EMACS%%,*}" = 'ghostel' ]]; then
    # Open a file in Emacs from the terminal
    e() { ghostel_cmd find-file-other-window "$@"; }

    # Open dired, defaulting to the current directory
    d() { ghostel_cmd dired-other-window "${1:-$PWD}"; }

    # Open file using sudo
    sedit() { ghostel_cmd find-file-other-window "/sudo::$@"; }
fi

# aliases
if [[ "$(uname)" == "Darwin" ]]; then
    alias noiseon="(afplay \"$HOME/Sounds/brown-noise.mp3\" > /dev/null 2>&1 &) && echo 'Brown noise started'"
    alias noiseoff="pkill -f 'afplay.*brown-noise' 2>/dev/null && echo 'Brown noise stopped' || echo 'No brown noise playing'"
elif [[ "$(uname)" == "Linux" ]]; then
    alias noiseon="(pw-play \"$HOME/Sounds/brown-noise.mp3\" > /dev/null 2>&1 &) && echo 'Brown noise started'"
    alias noiseoff="pkill -f 'pw-play.*brown-noise' 2>/dev/null && echo 'Brown noise stopped'"
fi

if [[ "$XDG_CURRENT_DESKTOP" == "ewm" && -f "$HOME/opt/ewm/etc/emacs-ewm.zsh" ]]; then
    source "$HOME/opt/ewm/etc/emacs-ewm.zsh"
fi

# path
export PATH="$HOME/bin:$HOME/.local/bin:$PATH"
