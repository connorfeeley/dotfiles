{ ... }:
{
  flake.modules.darwin."machines/MacBook-Pro" = { self, self', system, config, pkgs, lib, inputs', ... }:
    let
      inherit (config.networking) hostName;

      inherit (config.lib.dotfiles.secrets) secretsDir secretsGroup;

      inherit (self.modules) homeManager;
    in
    {
      ### === users ================================================================

      dotfiles.guardian = {
        enable = true;
        username = "cfeeley";
      };

      system.primaryUser = "cfeeley";

      # Get user and group ID
      users.users.cfeeley = {
        uid = 501;
        gid = 20;
      };

      # Fix Nix with MacOS Sequoia
      ids.gids.nixbld = 350;

      # home-manager.modules = [
      #   self.inputs.nix-colors.homeManagerModules.default
      #   self.inputs.sops-nix.homeManagerModules.sops
      #   self.inputs.nix-colors.homeManagerModule
      #   self.inputs.nixos-vscode-server.nixosModules.home
      #   self.inputs.nix-index-database.hmModules.nix-index
      #   self.inputs.plasma-manager.homeManagerModules.plasma-manager
      # ];
      home-manager.users = {
        "${config.dotfiles.guardian.username}" = {
          imports = [
            homeManager."profiles/core"
            homeManager."lib/home"
            homeManager."modules/buku"
            homeManager."modules/development/nix"
            homeManager."modules/development/rust"
            homeManager."modules/gpg-agent"
            homeManager."modules/input-leap"
            homeManager."modules/iterm2"
            homeManager."modules/mbsync-darwin"
            homeManager."modules/skhd"
            homeManager."modules/syncthing"
            homeManager."modules/theme"

            # NUR's homeManager module sets nixpkgs.overlays, which conflicts
            # with home-manager.useGlobalPkgs (warns in 26.05, will error later).
            # The overlay is already applied at the system pkgs level via
            # flake-modules/overlays.nix (inputs.nur.overlays.default).
            self.inputs.nix-colors.homeManagerModules.default
            self.inputs.sops-nix.homeManagerModules.sops
            self.inputs.nix-colors.homeManagerModule
            self.inputs.nixos-vscode-server.nixosModules.home
            self.inputs.nix-index-database.homeModules.nix-index
          ]
          ### Roles
          #
          # See results-06-home.md's duplicate-reference scan: pre-migration
          # this composed "workstation ++ macos ++ trusted ++ webdev ++
          # security ++ developer ++ emacs-config", where "trusted", "webdev",
          # "security" and "developer" all duplicated "roles/workstation"'s
          # own internal composition. A deferredModule reference carries no
          # path-based key to dedup a second listing the way `collective`'s
          # raw paths used to, so those redundant roles are not repeated here.
          ++ [
            homeManager."roles/workstation"
            homeManager."roles/macos"
            homeManager."roles/emacs-config"
          ]
          ### Profiles
          #
          # "profiles/core" (already listed above directly), "profiles/shells/fish"
          # (already provided by "roles/workstation" via "roles/shell"),
          # "profiles/aws" (already provided by "roles/workstation" via
          # "roles/webdev") and "profiles/emacs" (already provided by
          # "roles/emacs-config") are not repeated here; see the "Roles" note
          # above.
          ++ [
            homeManager."profiles/desktop/vnc"
            homeManager."profiles/work"
            homeManager."profiles/media"
            homeManager."profiles/sync"
          ];

          # imports = [ ../../home/modules/iterm2.nix ];
          _module.args.inputs = self.inputs;

          home = {
            username = "cfeeley";
            homeDirectory = lib.mkForce "/Users/cfeeley";
            stateVersion = "22.05";
          };
          programs.iterm2.enable = true;
        };
      };

      networking.hostName = "MacBook-Pro";

      networking.knownNetworkServices = [ "Wi-Fi" "iPhone USB" "Thunderbolt Bridge" ];

      # Use personal caches
      nix.caches = {
        enable = true;
        attic.enable = false;
        attic.upload.enable = true;
        cachix.enable = true;
      };

      # Tailscale MAS App
      programs.tailscale.enable = true;

      # Tailscale (open-source, CLI-only)
      # services.tailscale.enable = true;

      programs.direnv = {
        enable = true;
        nix-direnv.enable = true;
      };

      programs.amphetamine = {
        enable = true;
        withEnhancer = true;
      };

      services.input-leap = {
        enable = true;

        client = {
          enable = true;
          serverAddress = "workstation";
        };
      };

      age.secrets = {
        dotfiles-readme-update-access-token = {
          file = "${secretsDir}/dotfiles-readme-update-access-token.txt.age";
          group = secretsGroup;
        };
      };

      homebrew.casks = [
        { name = "malwarebytes"; }
        { name = "trader-workstation"; } # IBKR TWS
        { name = "inkscape"; }
      ];
    };
}
