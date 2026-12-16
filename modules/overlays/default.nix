# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause
{
  self,
  lib,
  inputs,
  ...
}: let
  # FIXME: split this to shared/nixos/darwin-specific
  overlays = [
    inputs.agenix.overlays.default
    inputs.emacs-overlay.overlay
    inputs.emacs-lsp-booster.overlays.default
    inputs.gitignore.overlay
    inputs.nur.overlays.default
    inputs.nvfetcher.overlays.default
    # FIXME: neovim-plusultra is pinned to an older nixpkgs and its tree-sitter
    # overlay still calls `tree-sitter.override { extraGrammars = ...; }`,
    # which was removed in nixpkgs 26.05. Re-enable once upstream is updated.
    # inputs.neovim-plusultra.overlays.default

    inputs.nix-xilinx.overlay

    inputs.nixpkgs-doc.overlays.default # add info outputs to nixpkgs.htmlDocs.nixpkgsManual

    # WARNING: the overlay doesn't work on darwin.
    # inputs.attic.overlays.default # Self-hosted, S3-backed Nix cache

    # Personal overlay: strip makeScope helpers and shadowed nixpkgs packages.
    (final: prev:
      builtins.removeAttrs (inputs.nurpkgs.overlays.default final prev) [
        "callPackage"
        "newScope"
        "overrideScope"
        "packages"
        "input-leap"
        "llama-cpp"
      ])

    packagesOverlay
  ];

  packagesOverlay = _final: prev: let
    inherit (prev.stdenv.hostPlatform) system;
    packagesFrom = inputAttr: inputAttr.packages.${system};
    legacyPackagesFrom = inputAttr: inputAttr.legacyPackages.${system};
  in {
    inherit (packagesFrom inputs.devenv) devenv;
    inherit (packagesFrom inputs.deploy) deploy-rs;
    inherit (packagesFrom inputs.deploy-flake) deploy-flake;
    inherit (packagesFrom inputs.nix-nil) nil;
    inherit (packagesFrom inputs.mmdoc) mmdoc;
    inherit (packagesFrom inputs.nix-search-cli) nix-search;
    inherit (packagesFrom inputs.nixd) nixd;
    inherit (packagesFrom inputs.xmonad-config) xmonad-config;
    inherit (packagesFrom inputs.attic) attic attic-server attic-client; # Using this instead of overlay for darwin compatibility

    nix-init = inputs.nix-init.packages.${system}.default;

    inherit
      (legacyPackagesFrom inputs.nixos-unstable)
      docker-compose
      nix-du
      nixfmt
      ;

    inherit
      (legacyPackagesFrom inputs.nixos-stable)
      element-desktop
      ;

    lib = prev.lib.extend (_lfinal: _lprev: {
      our = import ../../lib {
        lib = prev.lib;
      };
    });

    kitty =
      if prev.stdenv.isDarwin
      then (prev.kitty.overrideAttrs (_oldAttrs: {
        doCheck = false;
      }))
      else prev.kitty;

    llama-cpp =
      if prev.stdenv.hostPlatform.isDarwin
      then (prev.llama-cpp.overrideAttrs (oldAttrs: {
        disabledTests = (oldAttrs.disabledTests or []) ++ [ "test-quant-type-selection" ];
      }))
      else prev.llama-cpp;

    # Workaround: termite was removed from nixpkgs 26.05 but nix-darwin/nixos
    # still references pkgs.termite from their enableAllTerminfo terminfo list.
    # Alias to wezterm so `.terminfo` resolves to a valid (deduped) path.
    termite = prev.wezterm;

    # `buildFHSUserEnvBubblewrap` was renamed to `buildFHSEnvBubblewrap` in
    # nixpkgs 26.05. Several inputs (nix-xilinx, etc.) still reference the
    # old name; alias it back until they're updated.
    buildFHSUserEnvBubblewrap = prev.buildFHSEnvBubblewrap;
  }
  // lib.optionalAttrs prev.stdenv.isDarwin {
    inherit (self.packages.${system}) emacs-plus;
    emacsGitDarwin = inputs.darwin-emacs.packages.${system}.emacs-unstable;
  }
  // lib.optionalAttrs prev.stdenv.isLinux {
    inherit (packagesFrom inputs.nix-alien) nix-alien nix-index-update;
    inherit (packagesFrom inputs.nix-autobahn) nix-autobahn;
    inherit (packagesFrom inputs.nixpkgs-update) nixpkgs-update nixpkgs-update-doc;
    inherit (legacyPackagesFrom inputs.nixos-stable) chromium;

    # Disable gnome keyring ssh-agent - breaks GPG agent SSH integration by setting SSH_AUTH_SOCK.
    gnome-keyring = prev.gnome-keyring.overrideAttrs (oldAttrs: {
      configureFlags =
        oldAttrs.configureFlags
        or []
        ++ [
          "--disable-ssh-agent"
        ];
    });
  };
  nixpkgsConfig = {
    allowUnfree = true;
    allowUnsupportedSystem = true;

    permittedInsecurePackages = [
      "nodejs-16.20.2"
      "nix-2.15.3"
      "docker-24.0.9"
    ];
  };
in {
  config = {
    flake.overlays.packagesOverlay = packagesOverlay;
    flake.pkgsets = {
      inherit overlays;
      config = nixpkgsConfig;
      pkgs' = system: (import inputs.nixpkgs {
        inherit system overlays;
        config = nixpkgsConfig;
      });
    };

    perSystem = {
      self',
      system,
      config,
      pkgs,
      ...
    }: let
      pkgs' = self.pkgsets.pkgs' system;
    in {
      overlayAttrs = config.packages;
      _module.args = {
        pkgs = pkgs';
        lib = pkgs'.lib // {hm = inputs.home-manager.lib;};
      };
    };
  };
}
