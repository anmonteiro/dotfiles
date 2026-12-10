# dotfiles

## Nix profile

Install the profile on a new machine with Nix already installed:

```zsh
nix profile add -L -j40 "path:$HOME/monorepo/dotfiles#dotfiles" &&
  exec zsh
```

After local changes or updating the flakes, upgrade and remove older generations
and unused store paths. This also removes old rollback points:

```zsh
nix profile upgrade -L -j40 dotfiles &&
  nix profile wipe-history &&
  nix store gc &&
  exec zsh
```

## Copy-on-write worktrees

The Nix package list includes [git-cow](https://github.com/gabrielkoerich/git-cow),
using Git from the same nixpkgs input. On APFS, create worktrees with:

```shell
git cow add -b branch-name ../worktree-name
git cow list
```

The source and worktree must be on the same volume. Build caches are cloned
alongside tracked files; existing worktrees are not converted. Repositories with
submodules fall back to ordinary Git worktrees.

The git-cow release is pinned in `nix/homies/git-cow/default.nix`; `nix flake
update` does not update it. From this repository, update to the latest stable
GitHub release, refresh its source and Cargo hashes, and build it with:

```zsh
nix run -L .#nix-update -- --flake --use-github-releases --build git-cow
```

Then run the profile upgrade and cleanup commands above to install it. Release
updates are manual; no scheduled updater is configured.

## Symlinking to dotfiles

From [Git, dotfiles & Hardlinks](https://codingkilledthecat.wordpress.com/2012/08/08/git-dotfiles-and-hardlinks/):

symlinking files inside the repository out of it, into your home directory:

```shell
ln -sfn $PWD/nvim ~/.config/nvim
ln -sfn $PWD/rex ~/.config/rex
```

See [the Rex setup](rex/README.md) for importing the Taste terminal theme.

```shell
~ $ rm ~/.emacs.d
~ $ cd ~
~ $ ln -s dotfiles/.emacs.d .
```
