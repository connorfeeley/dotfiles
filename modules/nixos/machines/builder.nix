{ ... }:
{
  flake.modules.nixos."machines/builder" = { config, lib, modulesPath, pkgs, ... }: {
  imports = [ (modulesPath + "/profiles/macos-builder.nix") ];
}
  ;
}
