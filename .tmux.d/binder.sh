BINDER="$HOME/binder"
tmux set-environment BINDER "$BINDER"
MAN="$HOME/man"
tmux set-environment MAN "$MAN"
L="$HOME/L"
tmux set-environment L "$L"

tmux move-window -t 0

window() {
    tmux new-window -n "${2:-$(basename "$1")}" -c "$1"
}

MAKER="c k go"

project() {
    window "$1" "${2-}"
    tmux split-window -Z -v -c "$1"
    tmux send-keys -t 1 "C-l" "$MAKER"
    tmux send-keys -t 2 "C-l" "h"
}

tmux new-window -n "lit" -c "$L/lit"
tmux split-window -h -c "$L/private/lit"

window "$MAN"
project "$HOME_GIT_DIR/rootmos.tex"

case "$TMX_SESSION" in
    binder)
        window "$BINDER"
        ;;
    L)
        window "$L"
        project "$L/vfu1"
        project "$L/oau278"
        project "$L/oau282"
        ;;
    anteckningar)
        project "$BINDER/clopen"
        ;;
esac
