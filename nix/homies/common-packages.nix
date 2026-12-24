{
  pkgs,
  callPackage,
  lib,
  stdenv,
}:

let
  # Kitty is a GUI terminal. Keep it off headless Linux profiles so those
  # machines do not build or fetch kitty and its Mesa/Wayland/X11 closure.
  kitty =
    if stdenv.hostPlatform.isDarwin then
      callPackage ./kitty {
        inherit (pkgs.darwin) autoSignDarwinBinariesHook;
      }
    else
      null;

  # Tmux with a custom tmux.conf baked in. terminal-notifier is Darwin-only.
  tmux = callPackage ./tmux {
    terminal-notifier = if stdenv.hostPlatform.isDarwin then pkgs.terminal-notifier else null;
  };
  # Neovim's tests belong to the unwrapped derivation. Overriding the wrapper
  # leaves pkgs.neovim.passthru.unwrapped.doCheck enabled.
  neovimUnwrappedNoChecks = pkgs.neovim-unwrapped.overrideAttrs (old: {
    src = pkgs.neovim-src;
    doCheck = false;
    doInstallCheck = false;
    preCheck = lib.concatStringsSep "\n" [
      (old.preCheck or "")
      ''
        export XDG_RUNTIME_DIR="$NIX_BUILD_TOP/xdg-runtime"
        mkdir -p "$XDG_RUNTIME_DIR"
        chmod 700 "$XDG_RUNTIME_DIR"
      ''
    ];
  });
  neovimWrapped = pkgs.wrapNeovim neovimUnwrappedNoChecks {
    withPython3 = true;
    extraPython3Packages =
      ps: with ps; [
        pynvim
      ];
  };
  # nixpkgs' Linux wrapper deletes share/applications/nvim.desktop. Neovim
  # master installs org.neovim.nvim.desktop instead, so the unconditional rm
  # fails the build. Rewrite whichever file this source actually ships.
  neovimWithPython = neovimWrapped.overrideAttrs (old: {
    postBuild =
      let
        desktopRewrite = ''
          rm $out/share/applications/nvim.desktop
          substitute ${neovimUnwrappedNoChecks}/share/applications/nvim.desktop $out/share/applications/nvim.desktop \
            --replace-warn 'Name=Neovim' 'Name=Neovim wrapper'
        '';
        desktopRewriteFixed = ''
          if [ -e ${neovimUnwrappedNoChecks}/share/applications/nvim.desktop ]; then
            rm -f $out/share/applications/nvim.desktop
            substitute ${neovimUnwrappedNoChecks}/share/applications/nvim.desktop $out/share/applications/nvim.desktop \
              --replace-warn 'Name=Neovim' 'Name=Neovim wrapper'
          elif [ -e ${neovimUnwrappedNoChecks}/share/applications/org.neovim.nvim.desktop ]; then
            rm -f $out/share/applications/org.neovim.nvim.desktop
            substitute ${neovimUnwrappedNoChecks}/share/applications/org.neovim.nvim.desktop $out/share/applications/org.neovim.nvim.desktop \
              --replace-warn 'Name=Neovim' 'Name=Neovim wrapper'
          fi
        '';
      in
      lib.replaceStrings [ desktopRewrite ] [ desktopRewriteFixed ] (old.postBuild or "");
  });
  # LLVM 22 added a VFS argument before the environment variable in
  # ParseCommandLineOptions. nixd 2.9.4 still uses the old signature.
  nixdForProfile =
    if pkgs.nixd.version == "2.9.4" && lib.versionAtLeast pkgs.llvmPackages.llvm.version "22" then
      pkgs.nixd.override { llvmPackages = pkgs.llvmPackages_21; }
    else
      pkgs.nixd;
  zshForProfile =
    if stdenv.hostPlatform.isDarwin then
      # zsh 5.9 regenerated with Autoconf 2.73 tries C23 on Darwin, which hangs
      # in interactive external command substitutions and compdump.
      pkgs.zsh.overrideAttrs (old: {
        configureFlags = (old.configureFlags or [ ]) ++ [ "ac_cv_prog_cc_c23=no" ];
      })
    else
      pkgs.zsh;

in

with pkgs;
[
  bat
  cacert
  curl
  ocaml-ng.ocamlPackages_5_5.carl
  eza
  ffmpeg
  git
  git-cow
  gh
  glow
  gnupg
  htop
  jq
  nixdForProfile
  nixfmt
  neovimWithPython
  nix-zsh-completions
  procps
  python3
  silver-searcher-ng
  stylua
  fff
  fff-cli
  fff-mcp

  # for nvim
  ripgrep
  fd
  tree-sitter
  zshForProfile

  # Remote development
  devpod
  ty
  typescript-language-server
  nodejs_latest
  github-mcp-server
  bun
]
++ lib.optionals stdenv.hostPlatform.isDarwin [
  terminal-notifier
  kitty
]
++ [
  tmux
]
