function __fzf_reverse_isearch
    history merge
    history -z | fzf --read0 --print0 --height 40% --scheme=history --toggle-sort=ctrl-r -q "$(commandline)" | read -lz result
    and commandline -- $result
    commandline -f repaint
end
