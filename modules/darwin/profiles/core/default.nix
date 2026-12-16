{ ... }:
{
  flake.modules.darwin."profiles/core" = { config, lib, pkgs, ... }:
    let
      inherit (config.networking) hostName;
    in
    {
      nix = {
        optimise.automatic = false;
        settings = {
          auto-optimise-store = false; # Causes /nix/store/.links errors
          system-features = [ "benchmark" "big-parallel" ];
        };

        daemonProcessType = "Interactive";
        daemonIOLowPriority = false;
      };

      # HACK: MacOS doesn't have an /etc/hostname file
      environment.etc."hostname".text = "${hostName}";

      programs.bash = {
        enable = true;
        completion.enable = true;
      };

      programs.zsh.enable = true;

      programs.tmux.enableSensible = true;

      environment.enableAllTerminfo = false; # FIXME: switch back to 'true' once https://github.com/NixOS/nixpkgs/pull/522784 lands on a stable branch

      environment.systemPackages =
        let apple_complete = (lib.lowPrio pkgs.darwinPackages.apple_complete);
        in with pkgs; [
          #  Swiss Army Knife for macOS
          # => https://github.com/rgcr/m-cli
          m-cli
          mas
          terminal-notifier
          darwin.trash
          darwin.lsusb # <- lsusb for MacOS
          lsof

          # prefmanager # <- a tool for managing macOS defaults.

          macfuse-stubs # <- MacOS port of FUSE
          sshfs-fuse # <- sshfs for MacOS
          iproute2mac # <- MacOS implementation of iproute2
          apple_complete # <- bash completions for MacOS
          darwinPackages.maclaunch # <- Manage your macOS startup items.
          unixtools.net-tools
        ];

      # Recreate /run/current-system symlink after boot
      services.nix-daemon = {
        enableSocketListener = false; # 'true' causes connection refused error
      };

      homebrew = {
        enable = true;
        onActivation = {
          upgrade = false;
        };
        global = {
          brewfile = true; # Use generated Brewfile in the nix store
          autoUpdate =
            false; # Don't auto-update formulae when running brew manually
        };
        caskArgs = {
          require_sha = false; # Allow casks without checksums
          no_binaries = false; # Enable linking of helper executables
        };

        brews = [ ];
      };

      # Add homebrew and macports packages to PATH
      #
      # Explicit priority, not layout-dependent collection order: nix-darwin's
      # own environment module (modules/environment/default.nix) merges
      # `[ (makeBinPath cfg.profiles) ]` at the default priority (1000) with
      # `mkOrder 1200 [ "/usr/local/bin:..." ]`. This must sit strictly
      # between the two to keep the nix-managed profile paths ahead of
      # homebrew/macports, and homebrew/macports ahead of the system paths,
      # regardless of which file nix-darwin or this repo happens to traverse
      # first.
      environment.systemPath = lib.mkOrder 1100 [ "${config.homebrew.prefix}/bin" "/opt/local/bin" ];

      environment.pathsToLink = [ "/Applications" ];

      documentation = {
        # NOTE: All darwin-compatible documentation options are set in 'profiles/core'.
      };

      # Enable info and man pages
      programs = {
        info.enable = true;
        # Include "man" outputs of all systemPackages
        man.enable = true;
      };

      system.activationScripts.extraActivation.text = ''
        if [[ -d /nix ]]; then
          if [[ -e /nix/.fseventsd/no_log || ! -f /nix/.fseventsd/ignore ]]; then
            echo >&2 "Configuring /nix/.fseventsd/ignore (reboot required for fseventsd to take effect)..."
            mkdir -p /nix/.fseventsd
            # fseventsd checks no_log before ignore and skips ignore if no_log exists.
            rm -f /nix/.fseventsd/no_log
            touch /nix/.fseventsd/ignore
          fi
        fi
      '';

      # Used for backwards compatibility, please read the changelog before changing.
      # https://daiderd.com/nix-darwin/manual/index.html#opt-system.stateVersion
      # $ darwin-rebuild changelog
      system.stateVersion = 4;
    };
}
