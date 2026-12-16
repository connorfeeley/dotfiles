{ lib, fetchzip, stdenv, ... }:

stdenv.mkDerivation rec {
  pname = "mints";
  version = "122";

  src = fetchzip {
    url =
      "https://eclecticlight.co/wp-content/uploads/2026/07/mints${version}.zip";
    hash = "sha256-NrQ5490pMALmaYPD9KiYF1RBNwCP95MoALb9HIzQh7Y=";
    stripRoot = false;
  };

  installPhase = ''
    mkdir -p $out/Applications
    cp -r $src/mints${version}/Mints.app $out/Applications
  '';

  meta = {
    description =
      "A multifunction utility for viewing and exploring MacOS logs.";
    platforms = lib.platforms.darwin;
    homepage = "https://eclecticlight.co/mints-a-multifunction-utility/";
    maintainers = [ ];
  };
}
