{ lib, stdenv, fetchzip, fetchFromGitHub, ... }:
let
  spoonSources = fetchFromGitHub {
    owner = "Hammerspoon";
    repo = "Spoons";
    rev = "5c20bcecc380acff5f0f5df7a718c5679aaaf62a";
    hash = "sha256-LeMsmm/au7GbnETVAUNNABanjU1byXpYbzWG/5nT4sM=";
  };
in
stdenv.mkDerivation rec {
  pname = "hammerspoon";
  version = "1.1.1";

  src = fetchzip {
    url =
      "https://github.com/Hammerspoon/hammerspoon/releases/download/${version}/Hammerspoon-${version}.zip";
    hash = "sha256-H+SlUyUO8Lzu0CjpwWDNCGF54yxHCszGYJ3DRZePMiA=";
  };

  installPhase = ''
    mkdir -p $out/Applications/Hammerspoon.app
    mv ./* $out/Applications/Hammerspoon.app
    chmod +x "$out/Applications/Hammerspoon.app/Contents/MacOS/Hammerspoon"
  '';

  passthru.spoons = spoonSources;

  meta = {
    description = "Staggeringly powerful macOS desktop automation with Lua";
    license = lib.licenses.mit;
    homepage = "https://www.hammerspoon.org";
    platforms = lib.platforms.darwin;
  };
}
