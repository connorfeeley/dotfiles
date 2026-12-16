# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause

{
  perSystem = { lib, pkgs, system, ... }:
    let
      commonPackages = import ./_derivations/common { inherit pkgs; inherit (pkgs) callPackage; };

      pythonScope = pkgs.python3.pkgs.callPackage ./_derivations/python { };
      pythonPackages = {
        inherit (pythonScope) pwrbar;
        inherit (pkgs.python3Packages) aranet4;
      };

      installApplication = pkgs.callPackage ./_derivations/darwin/installApplication.nix { };
      darwinPackages = builtins.mapAttrs
        (_: v: pkgs.callPackage v { inherit installApplication; })
        {
          amphetamine-enhancer = ./_derivations/darwin-packages/amphetamine-enhancer.nix;
          hammerspoon = ./_derivations/darwin-packages/hammerspoon.nix;
          mints = ./_derivations/darwin-packages/mints;
          native-youtube = ./_derivations/darwin-packages/native-youtube.nix;
        };

      # Only packages available on the current system.
      filterSystem = lib.filterAttrs (_: v: lib.meta.availableOn { inherit system; } v);
    in
    {
      packages = filterSystem (commonPackages // pythonPackages // darwinPackages);
    };
}
