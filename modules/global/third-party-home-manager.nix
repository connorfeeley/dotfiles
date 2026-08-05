{ inputs, ... }:
{
  flake.modules.nixos."third-party/home-manager" = inputs.home-manager.nixosModules.home-manager;
  flake.modules.darwin."third-party/home-manager" = inputs.home-manager.darwinModules.home-manager;
}
