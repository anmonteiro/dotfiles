{
  lib,
  stdenv,
  tmux,
  fetchFromGitHub,
  ncurses,
  jemalloc,
  python3,
  terminal-notifier,
  writeShellScript,
  replaceVars,
  symlinkJoin,
  makeWrapper,
}:

let
  patchedTmux = tmux.overrideAttrs (old: {
    version = "next-3.9";
    src = fetchFromGitHub {
      owner = "tmux";
      repo = "tmux";
      rev = "69ca9d507cbc13ef6e1cc413bf9bff91067afc67";
      hash = "sha256-gVDk3vZEAC8PlIrBy0CaX1MIVZuP+4NkXM4iISljm1U=";
    };
    patches = (old.patches or [ ]) ++ [
      ./osc7501-hook.patch
    ];
    buildInputs = (old.buildInputs or [ ]) ++ lib.optional stdenv.hostPlatform.isDarwin jemalloc;
    configureFlags =
      (old.configureFlags or [ ]) ++ lib.optional stdenv.hostPlatform.isDarwin "--enable-jemalloc";
    postPatch = (old.postPatch or "") + ''
      substituteInPlace regress/input-common.inc \
        regress/osc7501-root-subscriptions.sh \
        --replace-fail 'PATH=/bin:/usr/bin' '# Keep the Nix build PATH.'
    '';
    doCheck = true;
    nativeCheckInputs = (old.nativeCheckInputs or [ ]) ++ [ python3 ];
    checkPhase = ''
      runHook preCheck
      export TEST_TMUX="$PWD/tmux"
      export TERMINFO_DIRS="${ncurses}/share/terminfo"
      (
        cd regress
        sh osc7501-root.sh
        sh osc7501-root-subscriptions.sh
      )
      python3 ${./test-notify.py} \
        --tmux "$TEST_TMUX" \
        --notify ${../../../.codex/notify.py} \
        --config ${./tmux.conf}
      runHook postCheck
    '';
  });
  notify = writeShellScript "codex-tmux-notify" ''
    exec ${python3}/bin/python3 ${../../../.codex/notify.py} \
      --tmux ${patchedTmux}/bin/tmux \
      --notifier ${terminal-notifier}/bin/terminal-notifier -- "$@"
  '';
  findCodex = writeShellScript "tmux-find-codex" ''
    exec ${python3}/bin/python3 ${./find-codex.py} \
      --tmux ${patchedTmux}/bin/tmux "$@"
  '';
  config = replaceVars ./tmux.conf {
    tmux_notify = notify;
    tmux_find_codex = findCodex;
  };
in

symlinkJoin {
  name = "tmux";
  buildInputs = [ makeWrapper ];
  paths = [ patchedTmux ];
  postBuild = ''
    wrapProgram "$out/bin/tmux" --add-flags "-f ${config}"
    ln -s ${findCodex} "$out/bin/tmux-find-codex"
  '';
}
