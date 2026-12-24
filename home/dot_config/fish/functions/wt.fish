# Loaded on first call because `wt config shell init fish` is too slow to run in every shell the async prompt spawns.
function wt
    command wt config shell init fish | source
    wt $argv
end
