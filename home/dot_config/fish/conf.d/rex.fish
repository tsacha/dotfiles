# rex-apply-settings leaves this marker when the Rex app could not take the settings (no window yet):
# a Rex terminal means a window is open, so retry here, in the background.
status is-interactive; or return
set -q REX_BLOCK; or return
test -e ~/.config/rex/.apply-pending; or return
~/.local/bin/rex-apply-settings &>/dev/null &
disown
