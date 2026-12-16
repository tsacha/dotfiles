# The Claude desktop app copies the environment it captures from this shell into every command it runs, as
# `export NAME=value` arguments, so exported secrets show up in plain text in `ps` and in session transcripts.
# Drop them only for that capture: terminals, the app's own Terminal panel and scripts keep them. gh in the
# app uses its keychain login. Sourced last (zz-) so it runs after the conf.d files that export secrets.
# To keep one secret in the app, add its name to claude_desktop_keep.
#
# The capture shell is an interactive login fish whose parent is "Claude Helper", with no TERM_PROGRAM and no
# __CFBundleIdentifier; the Terminal panel has the same parent but TERM_PROGRAM=claude-desktop (seen 2026-10-13).
status is-interactive; or return
set -l __claude_parent (ps -o comm= -p (string trim (ps -o ppid= -p $fish_pid)))
if string match -q '*/Claude Helper*' -- $__claude_parent; and test "$TERM_PROGRAM" != claude-desktop
    set -l claude_desktop_keep
    for name in (set --names --export)
        string match -qr '^(CLAUDE|ANTHROPIC)_' -- $name; and continue
        contains -- $name $claude_desktop_keep; and continue
        if string match -qir '(TOKEN|PASS|PASSWORD|SECRET|API_?KEY)$' -- $name
            set -e $name
        end
    end
end
