abbr --add ta task

set -gx SSH_AUTH_SOCK ~/.gnupg/S.gpg-agent.ssh

fish_add_path /opt/homebrew/bin

# rustup is keg-only: its proxies must shadow /opt/homebrew/bin so rust-toolchain.toml is honored.
fish_add_path /opt/homebrew/opt/rustup/bin
