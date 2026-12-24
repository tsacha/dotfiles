if test -x /opt/homebrew/opt/bun/bin/bun
    set -gx BUN_INSTALL /opt/homebrew/opt/bun
else if test -d ~/.bun/bin
    set -gx BUN_INSTALL ~/.bun
end
set -q BUN_INSTALL; and fish_add_path $BUN_INSTALL/bin
