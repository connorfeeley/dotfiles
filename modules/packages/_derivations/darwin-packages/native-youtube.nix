{ lib, fetchurl, installApplication, ... }:

let
  version = "3.2.7";
in
installApplication {
  name = "native-youtube-${version}";
  appName = "NativeYoutube.app";

  src = fetchurl {
    url =
      "https://github.com/Aayush9029/NativeYoutube/releases/download/v${version}/NativeYoutube-${version}.dmg";
    hash = "sha256-Uc6UC8Fz6U2DLeh38a7AgKLZPamphrAAoajDQZ0foa0=";
  };

  meta = {
    description = "Native YouTube app for macOS";
    license = lib.licenses.mit;
    homepage = "https://github.com/Aayush9029/NativeYoutube";
    platforms = lib.platforms.darwin;
  };
}
