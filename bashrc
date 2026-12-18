
USER=${USER:-"$(whoami)"}
if [ -e /etc/profile.d/nix.sh ]; then . /etc/profile.d/nix.sh; fi
if [ -e "$HOME/.nix-profile/etc/profile.d/nix.sh" ]; then . "$HOME/.nix-profile/etc/profile.d/nix.sh"; fi

