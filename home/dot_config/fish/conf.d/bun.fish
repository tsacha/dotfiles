if test -d ~/.bun/bin
    set -gx BUN_INSTALL ~/.bun
    fish_add_path $BUN_INSTALL/bin
end
