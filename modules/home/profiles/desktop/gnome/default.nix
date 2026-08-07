{ ... }:
{
  flake.modules.homeManager."profiles/desktop/gnome" = { config, lib, pkgs, ... }: {
  imports = [ ./_derivations/dconf.settings.nix ];
  config = lib.mkIf (!pkgs.stdenv.hostPlatform.isDarwin) {
    home.packages = with pkgs;
      [
        # https://github.com/gvolpe/dconf2nix
        dconf2nix
      ];

    qt.platformTheme.name = "adwaita";
    qt.style.package = pkgs.adwaita-qt;
    qt.style.name = "adwaita";

    # https://github.com/NixOS/nixpkgs/issues/174099
    services.gnome-keyring.enable = false;
  };
}
  ;
}
