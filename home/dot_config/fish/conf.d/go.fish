set -gx GOPATH $HOME/go
fish_add_path $GOPATH/bin

abbr --add dlvs dlv debug -l :2345 --accept-multiclient --headless
abbr --add dlvc dlv connect localhost:2345
