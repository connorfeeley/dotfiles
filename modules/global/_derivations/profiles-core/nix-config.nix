{ config, lib, pkgs, ... }:
let
  inherit (pkgs.stdenv.hostPlatform) isDarwin;

  # Extra public binary caches. These are *appended* to the platform default
  # (cache.nixos.org) via extra-substituters rather than replacing it, so the
  # default survives on both nix-darwin (mkAfter) and NixOS (mkDefault).
  # Mirrors the caches passed on the darwin-rebuild command line.
  extraSubstituters = [
    "https://nix-community.cachix.org"
  ];
in
{
  nix = {
    package = pkgs.nixVersions.latest;
    settings = {
      extra-substituters = extraSubstituters;
      # Let non-root trusted users use these caches too.
      trusted-substituters = extraSubstituters;

      sandbox = lib.mkDefault (!isDarwin);
      allowed-users = [
        "root"
        (if isDarwin then "@admin" else "@wheel")
      ];
      trusted-users = [
        "cfeeley"
      ] ++ lib.optionals (!isDarwin) [
        "nix-ssh"
      ];

      connect-timeout = 5;
      fallback = true;

      keep-outputs = false;
      keep-derivations = false;

      # The  number  of  seconds a downloaded tarball is considered fresh.
      tarball-ttl = 3600 * 12;

      # Remote builders should fetch as many dependencies as possible,
      # rather than waiting for the current host to upload them.
      builders-use-substitutes = true; # : default: false

      # Number of tail lines to print when a build fails
      log-lines = 25; # : default: 10

      # Whether to use the flake evaluation cache
      eval-cache = true;

      # Ignore exceptions inside 'tryEval' calls when using --debugger
      ignore-try = true;

      # Automatically collect garbage if free space drops below 1GiB
      min-free = 1024 * 1024 * 1024; # : default: -1
      # Garbage collect up to 10GiB when min-free is triggered
      max-free = 1024 * 1024 * 1024 * 10;

      # Default commit message for 'nix flake update --commit-lock-file'
      commit-lockfile-summary = "chore(flake): update lock";

      # How often (in seconds) to poll for locks
      build-poll-interval = 1;

      warn-dirty = false;

      allow-import-from-derivation = true;

      # TODO: consider adding 'auto-allocate-uids discard-references'
      experimental-features = [ "nix-command" "flakes" "ca-derivations" ];

      trusted-public-keys = [
        "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
      ];
    };

    gc = { automatic = false; };

    # FUP options.nix vendored at ../../modules/fup-options.nix
    linkInputs = true;
    generateRegistryFromInputs = true;
    generateNixPathFromInputs = true;
  };

  environment.systemPackages = with pkgs; [
    (writeShellApplication {
      name = "nix-stray-roots";
      runtimeInputs = [ config.nix.package pkgs.gnugrep ];
      text = ''
        nix-store --gc --print-roots | grep -E --color=auto -v "^(/nix/var|/run/\w+-system|\{memory)"
      '';
    })
  ];
}
