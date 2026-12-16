{ ... }:
{
  flake.modules.homeManager."profiles/desktop/word-processing" = { pkgs, ... }:
let
  inherit (pkgs.stdenv.hostPlatform) isDarwin;

  # Libreoffice is broken on darwin; while libreoffice-bin is darwin-only.
  # Select the correct package depending on the host system.
  libreofficePackage = with pkgs;
    if isDarwin then libreoffice-bin else libreoffice.overrideAttrs (old: {
      doCheck = false;
    });
in
{ home.packages = [ libreofficePackage ]; }
  ;
}
