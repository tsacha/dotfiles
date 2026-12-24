# rex-apply-settings leaves this marker when no Rex window could take the settings. A Rex terminal means a window is open, so retry.
status is-interactive; or return
set -q REX_BLOCK; or return
test -e ~/.config/rex/.apply-pending; or return
~/.local/bin/rex-apply-settings &>/dev/null &
disown
