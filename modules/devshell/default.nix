# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause

{
  perSystem = { inputs', pkgs, ... }: {
    devshells.default = import ./_derivations/dotfiles.nix { inherit pkgs inputs'; };
  };
}
