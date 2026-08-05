{ ... }:
{
  flake.modules.nixos."profiles/environments/hetzner-cloud" = { config, lib, modulesPath, pkgs, ... }:
let
  inherit (lib) mkEnableOption mkOption mkDefault types;

  cfg = config.environments.hetzner;
in
{
  options = {
    environments.hetzner.enable = mkOption {
      type = types.bool;
      description =
        "R/O (ish) flag indicating to home-manager that the target environment is a Hetzner VM.";
      default = true;
      readOnly = true;
    };

    environments.hetzner.tarpit.enable =
      mkEnableOption "Enable the endlessh-go tarpit";
  };

  imports = [ (modulesPath + "/profiles/qemu-guest.nix") ];

  config = {
    boot.tmp.cleanOnBoot = true;
    zramSwap.enable = true;
    networking.hostName = "h8tsner";
    users.users.root.openssh.authorizedKeys.keys = [
      "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAABAQDBxw8UnnH5Cizu7p9r4PFGDe/azUrdC0qA3K9GtWtvf/+l4dy044X3mI+hHVigTbxDH5viYcTiH6Lk+SHl2uZuX6fkzTBaFoonEJrKeCRS25TTMmas9g7D/maDoENEF1X0acs5Ffk3CAqKlOeynGPnj4M1ovUM8wyg1lsfZXA+LVr9GLLziiZSxVBBjG341hfVP3LFijj8qIAoDnBPrlLBjrrCsHXZa1QxjjyQADC5Ty7wgqLZqhfEEmkSdUEdkEt1lW4wzJzNXM/7F+iBmLTTp2KcUTPP2kyCU8YR+QvOMafB7ufmRoMf2ERjQtCwSJCYfEot3DBOvdgL0lFBTW4T /Users/cfeeley/.ssh/id_rsa"
    ];

    boot.loader.grub.device = "/dev/sda";
    boot.initrd.availableKernelModules =
      [ "ata_piix" "uhci_hcd" "vmw_pvscsi" "xen_blkfront" ];
    boot.initrd.kernelModules = [ "nvme" ];
    fileSystems."/" = {
      device = "/dev/sda1";
      fsType = "ext4";
    };

    services.earlyoom.enable = true;

    services.openssh = lib.mkDefault {
      enable = true;
      openFirewall = true;
      # Authorized keys and PermitRootLogin are set in ssh-host profile
    };

    ###
    ### SSH tarpit
    ###
    services.endlessh-go = {
      inherit (cfg.tarpit) enable;

      # Open a port in the firewall. What good is a tarpit otherwise?
      openFirewall = cfg.tarpit.enable;

      # Run on port 22 for maximum fun.
      # NOTE: will conflict unless OpenSSH port is changed in hosts.toml! (this is by design)
      port = 22;

      # Geolocate IP addresses
      extraOptions = [
        "-geoip_supplier max-mind-db"
        "-max_mind_db ${pkgs.clash-geoip}/etc/clash/Country.mmdb"
      ];

      # Listen for prometheus queries ONLY on the "internal" (to me) tailscale address.
      prometheus = {
        enable = true;
        listenAddress =
          (lib.our.peers.getHost config.networking.hostName).tailscale;
        port = 2112;
      };
    };
    networking.firewall.interfaces.tailscale0.allowedTCPPorts = [ 2112 ];

    # Bluesky feed
    networking.firewall.allowedTCPPorts = [ 8000 ];

    ###
    ### Prometheus node
    ###
    services.prometheus.exporters = {
      node = {
        enable = true;
        enabledCollectors = [ "systemd" ];
        port = 9012;
      };
    };
  };
}
  ;
}
