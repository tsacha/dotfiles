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

- [x] Brewfile, sauf `acli` (checksum refusé par Homebrew, à réessayer) et les
      extensions VS Code (à relancer une fois `code` dans le `PATH`).
- [x] `chezmoi apply` et `verify`. Si l'app Rex n'a aucune fenêtre ouverte, le
      script Rex affiche un avertissement : ouvrir une fenêtre puis lancer
      `rex do apply_settings themes_dir=$HOME/.config/rex/themes`.
- [ ] Déconnexion / reconnexion.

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

## 6. Réglages hors dotfiles

- [x] Remaps clavier sans Karabiner : `~/.local/bin/keyremap` (hidutil) lancé
      au login par le LaunchAgent `dotfiles.keyremap`, installé par
      `chezmoi apply`. Aucune permission à donner. Caps↔Échap partout,
      Cmd↔Option à droite sur le clavier interne, Cmd↔Option à gauche et
      `§`→`` ` `` sur les claviers Logitech. Un clavier branché après le login
      n'a pas ses remaps spécifiques : relancer `keyremap`.
- [x] gpg-agent démarré au login par le LaunchAgent `dotfiles.gpg-agent`,
      installé par `chezmoi apply`. Il le relance aussi dans la minute s'il
      s'arrête. Sans lui, SSH ne trouve plus la YubiKey après un redémarrage.
- [ ] Cmd+F7 (thème clair/sombre) : dans l'app Raccourcis, créer un raccourci
      « Exécuter un script shell » avec
      `PATH=/opt/homebrew/bin:$PATH ~/.scripts/theme_switch.sh`, lui donner le
      raccourci clavier Cmd+F7, et activer Réglages › Avancé › « Autoriser
      l'exécution des scripts ».
- [x] Shell par défaut : fish, réglé par `chezmoi apply` (script
      `run_once_after_default-shell`). Il ajoute fish à `/etc/shells` (sudo) et
      lance `chsh` (mot de passe du compte).

## 7. Vérification finale

- [ ] `brew bundle check`, `chezmoi verify`, signature git, accès SSH.
