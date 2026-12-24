# Installation macOS (Apple Silicon)

## 0. Avant de commencer

On part d'une session ouverte après l'assistant de configuration de macOS, avec
la YubiKey à portée de main : les clones SSH, le déchiffrement du dépôt
`security` et les commits signés passent par elle.

Le layout Ergo-L arrive avec `chezmoi apply` (étape 4). D'ici là, on tape avec
le layout choisi dans l'assistant. Pour avoir Ergo-L tout de suite :

```bash
curl -fsSL -o /tmp/ergol.keylayout https://github.com/Nuclear-Squid/ergol/releases/download/ergol-v1.0.2/ergol.keylayout
sudo install -m 644 /tmp/ergol.keylayout "/Library/Keyboard Layouts/ergol.keylayout"
```

puis Réglages › Clavier › Méthodes de saisie › ajouter `French (Ergo-L)`
(version standard, **sans angle-mod**).

## 1. Command Line Tools

```bash
xcode-select --install
```

Valider la fenêtre qui s'ouvre, puis vérifier avec `xcode-select -p`.

## 2. Homebrew

```bash
/bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
eval "$(/opt/homebrew/bin/brew shellenv zsh)"
```

L'installeur demande le mot de passe du compte. Le `eval` ne vaut que pour
l'onglet en cours : à refaire dans chaque nouvel onglet zsh jusqu'au passage à
fish (étape 4).

## 3. YubiKey / GPG / SSH

Les clones passent en SSH par la YubiKey. On pose à la main le minimum pour que
l'agent GPG serve de clé SSH : les deux fichiers écrits ici ont le même contenu
que ceux de chezmoi, qui les reprendra à l'étape 4.

```bash
brew install gnupg pinentry-mac
mkdir -p ~/.gnupg && chmod 700 ~/.gnupg
printf 'enable-ssh-support\npinentry-program /opt/homebrew/bin/pinentry-mac\ndefault-cache-ttl 3600\nmax-cache-ttl 28800\n' > ~/.gnupg/gpg-agent.conf
printf 'reader-port Yubico Yubi\ndisable-ccid\n' > ~/.gnupg/scdaemon.conf
gpgconf --kill gpg-agent
export SSH_AUTH_SOCK=$(gpgconf --list-dirs agent-ssh-socket)
gpg --card-status
printf 'fetch\nquit\n' | gpg --no-tty --command-fd 0 --edit-card
gpg --list-secret-keys
ssh-add -L
ssh -o StrictHostKeyChecking=accept-new -T git@codeberg.org
ssh -o StrictHostKeyChecking=accept-new -T git@github.com
```

La clé publique vient de la YubiKey elle-même : `fetch` télécharge l'URL
enregistrée sur la carte (« URL of public key » dans `gpg --card-status`).

`gpg --list-secret-keys` doit afficher `sec#` et des sous-clés `ssb>` : les
clés privées restent sur la YubiKey. `gpg --card-status` crée les stubs pour la
carte branchée. Avec une autre YubiKey, il suffit de relancer la commande.
`ssh -T` demande le PIN dans pinentry-mac.

L'`export SSH_AUTH_SOCK` ne vaut que pour l'onglet en cours : rester dans le
même onglet pour l'étape suivante.

## 4. Dotfiles publics

`chezmoi apply` n'installe pas le Brewfile : il le copie seulement dans
`~/Brewfile`. Les scripts chezmoi ont besoin de fish et de bun, donc on lance
`brew bundle` avant :

```bash
brew install chezmoi
mkdir -p ~/Git
git clone ssh://git@codeberg.org/tsacha/dotfiles.git ~/Git/dotfiles
git -C ~/Git/dotfiles remote add gh git@github.com:tsacha/dotfiles.git
brew bundle --file=~/Git/dotfiles/home/Brewfile
chezmoi -S ~/Git/dotfiles apply
chezmoi -S ~/Git/dotfiles verify
```

## 5. Configuration privée

Dans un nouveau terminal : `chezmoi apply` a passé le shell à fish, qui règle
`SSH_AUTH_SOCK` et fournit l'alias `cms`.

```fish
git clone ssh://git@codeberg.org/tsacha/security ~/Git/security
git -C ~/Git/security remote add gh git@github.com:tsacha/security.git
cms apply
```

Chaque fichier chiffré passe par la YubiKey (PIN dans pinentry-mac).
