# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause

{
  perSystem = { config, lib, pkgs, inputs', system, ... }:
    let
      importers = import ../../lib/importers.nix { inherit lib; };

      commonPackages = import ../../packages/common { inherit pkgs; inherit (pkgs) nodePackages callPackage; };

      pythonScope = pkgs.python3.pkgs.callPackage ../../packages/python { };
      pythonPackages = { inherit (pythonScope) aranet4 pwrbar; };

      installApplication = pkgs.callPackage ../../packages/darwin/installApplication.nix { };
      darwinPackages = builtins.mapAttrs
        (_: v: pkgs.callPackage v { inherit installApplication; })
        (importers.flattenTree (importers.rakeLeaves ../../darwin/packages));

      # Only packages available on the current system.
      filterSystem = lib.filterAttrs (_: v: lib.meta.availableOn { inherit system; } v);
    in
    {
      packages = filterSystem (commonPackages // pythonPackages // darwinPackages);

      devshells.default = import ../../shell/dotfiles.nix { inherit pkgs inputs'; };
    };
}
