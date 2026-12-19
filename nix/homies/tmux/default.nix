{
  stdenv,
  tmux,
  python3,
  # Passed explicitly by common-packages.nix. A default of null keeps
  # callPackage from requiring the Darwin-only package on Linux; the caller
  # also overrides it so the pkgs.terminal-notifier thunk is never forced.
  terminal-notifier ? null,
  writeShellScript,
  replaceVars,
  symlinkJoin,
  makeWrapper,
}:

let
  # terminal-notifier is Darwin-only (it shells out to xcodebuild). Linux gets
  # a no-op so the notify hook still has a --notifier path and this package
  # never evaluates the real derivation.
  notifier =
    if stdenv.hostPlatform.isDarwin then
      "${terminal-notifier}/bin/terminal-notifier"
    else
      writeShellScript "terminal-notifier-noop" ''
        exit 0
      '';
  notify = writeShellScript "codex-tmux-notify" ''
    exec ${python3}/bin/python3 ${../../../.codex/notify.py} \
      --tmux ${tmux}/bin/tmux \
      --notifier ${notifier} -- "$@"
  '';
  findCodex = writeShellScript "tmux-find-codex" ''
    exec ${python3}/bin/python3 ${./find-codex.py} \
      --tmux ${tmux}/bin/tmux "$@"
  '';
  config = replaceVars ./tmux.conf {
    tmux_notify = notify;
    tmux_find_codex = findCodex;
  };
in

symlinkJoin {
  name = "tmux";
  buildInputs = [ makeWrapper ];
  paths = [ tmux ];
  postBuild = ''
    wrapProgram "$out/bin/tmux" --add-flags "-f ${config}"
    ln -s ${findCodex} "$out/bin/tmux-find-codex"
  '';
}
