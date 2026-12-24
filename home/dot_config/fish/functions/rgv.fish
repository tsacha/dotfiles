function rgv
    set -l search
    if set -q argv[1]
        set search $argv[1]
        set --erase argv[1]
    end

    commandline -j (
        string join " " (
            rg --color=always --line-number --no-heading --smart-case $argv "$search" |
                fzf --delimiter ':' --ansi \
                    --preview "bat -p --color=always {1} --highlight-line {2}" \
                    --preview-window '~8,+{2}-5' | awk -F ':' '{print "nvim "$1 " +" $2}'
        )
    )
end
