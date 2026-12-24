function envsource
    for line in (cat $argv | string match -rv '^\s*(#|$)')
        set -l kv (string split -m 1 = -- $line)
        set -gx $kv[1] (string trim -c '\'"' -- $kv[2])
        echo "Exported key $kv[1]"
    end
end
