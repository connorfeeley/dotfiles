{ config, ... }:
let
  inherit (config.flake.modules) generic darwin;
in
{
  flake.modules.darwin = {
    "roles/workstation" = {
      imports = [
        generic."profiles/fonts/common"
        generic."profiles/secrets"
        generic."profiles/flox"

        darwin."profiles/system-defaults"
        darwin."profiles/distributed-build"

        darwin."profiles/gui"
        darwin."profiles/homebrew"
        darwin."profiles/emacs"
        darwin."profiles/development"
        # darwin."profiles/virtualization/docker"
      ];
    };

    "roles/server" = {
      imports = [
        generic."profiles/fonts/common"
        generic."profiles/secrets"
        generic."profiles/flox"

        darwin."profiles/system-defaults"
        darwin."profiles/distributed-build"

        # darwin."profiles/virtualization/podman"
      ];
    };
  };
}
