# ##
### x86_64-linux remote builder VM hosted on local Proxmox.
### See ./install.md for the manual bootstrap procedure.

{ ... }:
{
  flake.modules.nixos."machines/proxmox-builder" = {
  config,
  lib,
  pkgs,
  primaryUser,
  modulesPath,
  ...
}:
{
  ### === networking ================================================================

  networking = {
    hostName = "proxmox-builder";
    domain = "";
    useDHCP = lib.mkDefault true;
  };

  ### === timezone =================================================================

  time.timeZone = "America/Toronto";
  environment.sessionVariables.TZ = "${config.time.timeZone}";

  ### === users ====================================================================

  dotfiles.guardian.enable = true;
  dotfiles.guardian.username = "cfeeley";

  users.mutableUsers = false;
  users.users.root.hashedPassword = "$6$V/uLpKYBvGk/Eqs7$IMguTPDVu5v1B9QBkPcIi/7g17DPfE6LcSc48io8RKHUjJDOLTJob0qYEaiUCAS5AChK.YOoJrpP5Bx38XIDB0";
  users.users.cfeeley = {
    uid = 1000;
    isNormalUser = true;
    initialHashedPassword = "$6$V/uLpKYBvGk/Eqs7$IMguTPDVu5v1B9QBkPcIi/7g17DPfE6LcSc48io8RKHUjJDOLTJob0qYEaiUCAS5AChK.YOoJrpP5Bx38XIDB0";
    hashedPassword = "$6$V/uLpKYBvGk/Eqs7$IMguTPDVu5v1B9QBkPcIi/7g17DPfE6LcSc48io8RKHUjJDOLTJob0qYEaiUCAS5AChK.YOoJrpP5Bx38XIDB0";
    openssh.authorizedKeys.keys = primaryUser.authorizedKeys;
    extraGroups = [
      "wheel"
      "cfeeley"
      "secrets"
    ];
    shell = pkgs.fish;
  };

  home-manager.users = {
    cfeeley = hmArgs: {
      home.stateVersion = "23.11";
    };
  };

  ### === services =================================================================

  services.openssh.enable = true;

  # cfeeley needs to be a trusted user so the Mac can substitute & build via the
  # Nix daemon over SSH. nix.sshServe handles its own key list separately
  # (see nixos/profiles/builder.nix).
  nix.settings.trusted-users = [
    "root"
    "cfeeley"
    "@wheel"
  ];

  # Build aarch64-linux derivations via QEMU user-mode emulation. The binfmt
  # module also adds aarch64-linux to nix.settings.extra-platforms so the daemon
  # accepts and builds those jobs.
  boot.binfmt.emulatedSystems = [ "aarch64-linux" ];

  # Sign locally-built paths so MacBook-Pro can use this host as a substituter
  # (see nixos/modules/substituter.nix; signs with the shared workstation key).
  substituter.enable = true;

  ### === misc =====================================================================

  system.stateVersion = "23.11";

  ### === boot ====================================================================
  ### qemu-guest.nix is brought in transitively via ./_derivations/hardware-configuration.nix.
  ### Bootloader config lives here because nixos-generate-config does not emit it.

  boot.loader.grub.enable = true;
  boot.loader.grub.device = "/dev/sda";

  imports = [ ./_derivations/hardware-configuration.nix ];
}
  ;
}
