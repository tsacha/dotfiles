# Not named nvm.fish: that name belongs to the conf.d file installed by jorgebucaran/nvm.fish.
status is-interactive; or return

function _nvm_auto_use --on-variable PWD
    set -l dir $PWD
    set -l pin
    while not set pin (path filter -f $dir/{.nvmrc,.node-version})[1]
        test $dir = /; and break
        set dir (path dirname $dir)
    end

    if test -z "$pin"
        set -q _nvm_auto_pin; and nvm deactivate --silent
        set -e _nvm_auto_pin
        return
    end

    # Keyed on content too, so a branch switch that edits .nvmrc is picked up on the next cd.
    set -l key $pin:(string trim <$pin)
    test "$key" = "$_nvm_auto_pin"; and return
    set -g _nvm_auto_pin $key
    nvm use --silent
end

_nvm_auto_use
