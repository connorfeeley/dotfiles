{ ... }:
{
  flake.modules.nixos."profiles/virtualisation/guests/parallels" = { config, lib, modulesPath, pkgs, ... }: {
  disabledModules = [ "virtualisation/parallels-guest.nix" ];

  imports =
    [ (modulesPath + "/profiles/qemu-guest.nix") ./_derivations/parallels-guest.nix ];

  nixpkgs.config.allowUnfreePredicate = pkg:
    builtins.elem (lib.getName pkg) [ "prl-tools" ];

  hardware.parallels = {
    enable = true;
    package = config.boot.kernelPackages.callPackage ./_derivations/prl-tools.nix { };
  };
}
  ;
}
