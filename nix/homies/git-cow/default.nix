{
  lib,
  rustPlatform,
  fetchFromGitHub,
  makeWrapper,
  git,
  coreutils,
  stdenv,
}:

rustPlatform.buildRustPackage {
  pname = "git-cow";
  version = "0.6.0";

  src = fetchFromGitHub {
    owner = "gabrielkoerich";
    repo = "git-cow";
    rev = "25f2857249add4d859dea938fe53fd1a36523e4a";
    hash = "sha256-V+phfeudzOQj6i8oH2rStvNuE5G1O6IS04nldJ2VRsc=";
  };

  cargoHash = "sha256-BoZa6msqdwRjqv/RD4bMPr82jpdSyqne+Yo+hqA18iQ=";

  nativeBuildInputs = [ makeWrapper ];
  nativeCheckInputs = [ git ];

  postInstall = ''
    wrapProgram "$out/bin/git-cow" \
      --prefix PATH : ${lib.makeBinPath ([ git ] ++ lib.optional stdenv.hostPlatform.isLinux coreutils)}
  '';

  meta = {
    description = "Copy-on-write Git worktrees with shared build caches";
    homepage = "https://github.com/gabrielkoerich/git-cow";
    license = lib.licenses.mit;
    mainProgram = "git-cow";
    platforms = lib.platforms.linux ++ lib.platforms.darwin;
  };
}
