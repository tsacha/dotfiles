# Installation macOS (Apple Silicon)

Installation d'un Mac neuf, de zéro. Chaque étape cochée a été faite et
vérifiée.

## 0. Prérequis (à la main)

- [x] Layout Ergo-L standard (**sans angle-mod**) copié dans
      `/Library/Keyboard Layouts/ergol.keylayout` puis sélectionné
      (`French (Ergo-L)`).
- [x] Rex installé, remote host activé.
- [x] Session à distance (SSH) activée : Réglages › Général › Partage.

## 1. Command Line Tools

```bash
xcode-select --install
```

Valider la fenêtre qui s'ouvre, puis vérifier avec `xcode-select -p`.

- [x] Fait.

## 2. Homebrew

```bash
/bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
eval "$(/opt/homebrew/bin/brew shellenv zsh)"
```

- [x] Fait.

## 3. YubiKey / GPG / SSH

Tout le reste passe par la YubiKey : les clones en SSH, le déchiffrement du
dépôt `security`, les commits signés. On la configure donc avant de cloner quoi
que ce soit. Les deux fichiers de config écrits ici seront ensuite repris par
chezmoi.

```bash
brew install gnupg pinentry-mac
mkdir -p ~/.gnupg && chmod 700 ~/.gnupg
printf 'enable-ssh-support\npinentry-program /opt/homebrew/bin/pinentry-mac\ndefault-cache-ttl 600\nmax-cache-ttl 7200\n' > ~/.gnupg/gpg-agent.conf
printf 'reader-port Yubico Yubi\ndisable-ccid\n' > ~/.gnupg/scdaemon.conf
gpgconf --kill gpg-agent
export SSH_AUTH_SOCK=$(gpgconf --list-dirs agent-ssh-socket)
gpg --fetch-keys https://keys.openpgp.org/vks/v1/by-fingerprint/50C5DE2634B79DEA87206C8B27165D579CEB4919
gpg --card-status
gpg --list-secret-keys
ssh-add -L
ssh -o StrictHostKeyChecking=accept-new -T git@github.com
```

`gpg --list-secret-keys` doit afficher `sec#` et des sous-clés `ssb>` : les
clés privées restent sur la YubiKey. `gpg --card-status` crée les stubs pour la
carte branchée. Avec une autre YubiKey, il suffit de relancer la commande.
`ssh -T` demande le PIN dans pinentry-mac.

- [x] Fait.

## 4. Dotfiles publics

Le Mac s'endort après une minute sur batterie. Pendant l'installation, le garder
éveillé dans un onglet à part (fermer l'onglet pour revenir à la normale) :

```bash
caffeinate -dims
```

`chezmoi apply` n'installe pas le Brewfile : il le copie seulement dans
`~/Brewfile`. Les scripts chezmoi ont besoin de fish et de bun, donc on lance
`brew bundle` avant :

```bash
brew install chezmoi
mkdir -p ~/Git
git clone git@github.com:tsacha/dotfiles.git ~/Git/dotfiles
brew bundle --file=~/Git/dotfiles/home/Brewfile
chezmoi -S ~/Git/dotfiles apply
chezmoi -S ~/Git/dotfiles verify
```

- [x] `brew bundle` : `code` doit être dans le `PATH` (`/opt/homebrew/bin/code`,
      fourni par le cask) pour les extensions VS Code. Si une formule échoue sur
      une somme de contrôle, regarder d'abord ce qui a été téléchargé (`file`
      sur l'archive) : un filtrage web peut renvoyer une page HTML à la place.
      Ne jamais contourner la vérification.
- [x] `chezmoi apply` et `verify`.
- [x] Redémarrage (déconnexion / reconnexion au minimum).

Le Brewfile couvre aussi les outils repris d'une installation précédente
(pnpm, sd, prettier pour conform.nvim, kaf, sops, sofka, casks ant, vercel,
discord). Hors Homebrew, à la main si besoin : les outils `uv tool` et les
wrappers propres à un projet.

`chezmoi` n'a pas de source par défaut sur cette machine : toujours passer
`-S ~/Git/dotfiles` (ou l'alias fish).

## 5. Configuration privée

Le shell est encore zsh : `SSH_AUTH_SOCK` n'est réglé que par la config fish.
On le règle à la main pour le clone.

```bash
gpgconf --launch gpg-agent
export SSH_AUTH_SOCK=$(gpgconf --list-dirs agent-ssh-socket)
git clone ssh://git@codeberg.org/tsacha/security ~/Git/security
fish -c 'cms apply'
```

Chaque fichier chiffré passe par la YubiKey (PIN dans pinentry-mac).

- [x] Fait.

### Claude Code

La config globale (`~/.claude` : `settings.json`, `CLAUDE.md`, hooks, skills)
vient du dépôt privé, avec `cms apply`. Ensuite :

1. Lancer `claude` dans un terminal Rex, pas en SSH : le jeton va dans le
   trousseau. Au premier lancement, Claude installe les plugins déclarés dans
   `settings.json` (certains passent par SSH GitHub).
2. `rex skill setup --session-naming` : skill `rex` et son hook. Sans
   `--session-naming`, `settings.json` ne correspond plus à la source.
3. Authentifier les MCP avec `/mcp`.

Claude réécrit `settings.json` quand on change l'effort ou le thème :
`cms re-add ~/.claude/settings.json` pour garder le changement, sinon
`cms apply` l'écrase.

- [x] Fait.

## 6. Ce que `chezmoi apply` met en place sur macOS

Rien à faire à la main, sauf les confirmations indiquées.

- [x] **Réglages système** (`run_onchange_macos-defaults`) : layout Ergo-L
      standard, Dock, trackpad, barre de menus, captures, raccourcis clavier,
      pas de restauration des fenêtres.
- [x] **Shell par défaut fish** (`run_once_after_default-shell`) : ajoute fish à
      `/etc/shells` (sudo) et lance `chsh` (mot de passe du compte). Plugins
      fisher installés par `run_once_fish.sh`.
- [x] **Remaps clavier sans Karabiner** : `~/.local/bin/keyremap` (hidutil),
      lancé au login par le LaunchAgent `dotfiles.keyremap`. Aucune permission
      à donner. Caps↔Échap partout, Cmd↔Option à droite sur le clavier interne,
      Cmd↔Option à gauche et `§`→`` ` `` sur les claviers Logitech. Un clavier
      branché après le login n'a pas ses remaps spécifiques : relancer
      `keyremap`.
- [x] **gpg-agent toujours démarré** : LaunchAgent `dotfiles.gpg-agent`, au
      login puis toutes les minutes (`gpgconf --launch`, sans effet si l'agent
      tourne). Sans lui, SSH ne trouve plus la YubiKey après un redémarrage.
- [x] **Cmd+F7 bascule le thème clair/sombre** : `chezmoi apply` compile
      `~/.local/bin/hotkey` (Swift, `RegisterEventHotKey` : ni Accessibilité ni
      Surveillance des entrées) et charge le LaunchAgent `dotfiles.hotkey`.
      Demande les Command Line Tools (`swiftc`). À la première bascule,
      accepter « hotkey veut contrôler System Events ». Vérifier :
      `launchctl print gui/$(id -u)/dotfiles.hotkey | grep state`.
- [x] **Rex** : police GeistMono Nerd Font Mono, thèmes Rose Pine / Rose Pine
      Dawn et réglages de `~/.config/rex/settings.lua`, appliqués par
      `~/.local/bin/rex-apply-settings`. Si l'app Rex n'a pas encore de fenêtre,
      le script laisse `~/.config/rex/.apply-pending` et le premier terminal Rex
      ouvert réapplique les réglages (`conf.d/rex.fish`). À la main :
      `rex-apply-settings`.
- [x] **fish** : la config publique vient de `~/.config/fish`, les `conf.d`
      privés de `cms apply`. `fish_variables` n'est pas versionné : les
      variables universelles viennent de `conf.d`.

## 7. Réglages à la main

- [ ] Rex : largeur de la barre latérale, à la souris.

## 8. Vérification finale

- [x] `brew bundle check --file=~/Git/dotfiles/home/Brewfile`
- [x] `chezmoi -S ~/Git/dotfiles verify`
- [x] `ssh -T git@github.com` dans un shell sans `SSH_AUTH_SOCK` (passe par
      `IdentityAgent`)
- [ ] Commit signé depuis le nouveau Mac
