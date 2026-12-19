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

The git-cow release is packaged in `nix-overlays` and exposed as
`legacyPackages.<system>.git-cow`. Update that overlay package, then bump the
`nix-overlays` flake input here and run the profile upgrade and cleanup
commands above to install it.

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
