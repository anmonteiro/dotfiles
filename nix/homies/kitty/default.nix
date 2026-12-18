{
  kitty,
  lib,
  symlinkJoin,
  stdenv,
  makeBinaryWrapper,
  autoSignDarwinBinariesHook ? null,
}:

let
  conf = ./kitty.conf;
in

symlinkJoin {
  name = "kitty";
  nativeBuildInputs = [
    makeBinaryWrapper
  ] ++ lib.optionals (stdenv.hostPlatform.isDarwin && autoSignDarwinBinariesHook != null) [
    autoSignDarwinBinariesHook
  ];
  paths = [ kitty ];
  postBuild = ''
    ${
      if stdenv.hostPlatform.isDarwin then
        ''
          wrapProgram "$out/Applications/kitty.app/Contents/MacOS/kitty" --add-flags "--config ${conf}"
        ''
      else
        ""
    }
    wrapProgram "$out/bin/kitty" --add-flags "--config ${conf}"
  '';
}
