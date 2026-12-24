# The Claude desktop app copies the environment of this shell into every command it runs as `export NAME=value`
# arguments, which puts secrets in `ps` and in transcripts. Drop them for that capture shell only: its parent is
# "Claude Helper", and the app's Terminal panel sets TERM_PROGRAM=claude-desktop. zz- makes it run after the files
# that export secrets. Add a name to claude_desktop_keep to keep that secret in the app.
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
