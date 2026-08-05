{ ... }:
{
  flake.modules.nixos."modules/substituter" = { self, config, lib, pkgs, ... }:
let
  inherit (self.collective.peers) networks;

  cfg = config.substituter;
in
{
  options.substituter = {
    enable = lib.mkEnableOption "Whether to make the host a Nix substituter.";

    hostName = lib.mkOption {
      type = lib.types.str;
      default = config.networking.hostName;
      description = "Hostname for the substituter.";
    };
  };

  config = lib.mkIf cfg.enable {
    # Mint a per-host binary cache signing key on first boot. This replaces
    # the former shared workstation key, which was lost when that host was
    # decommissioned (its agenix secret is unrecoverable). Ordered before
    # nix-daemon so the key exists before the daemon signs any built path.
    systemd.services.generate-nix-cache-key = {
      wantedBy = [ "multi-user.target" ];
      before = [ "nix-daemon.service" ];
      serviceConfig.Type = "oneshot";
      path = [ pkgs.nix ];
      script = ''
        [[ -f /etc/nix/cache-priv-key.pem ]] && exit
        nix-store --generate-binary-cache-key ${config.networking.hostName}.${networks.tailscale.domain}-1 /etc/nix/cache-priv-key.pem /etc/nix/cache-pub-key.pem
      '';
    };

    nix.settings = {
      # Sign locally-built paths with this host's own key (generated above).
      secret-key-files = [ "/etc/nix/cache-priv-key.pem" ];

      # Trust this host's own key.
      trusted-public-keys = [
        "proxmox-builder.elephant-vibes.ts.net-1:ZyjkegfsdXi+5C6rP3X3Pp1oUr6HmFVsKZT/rn+Im7I="
      ];
    };
  };
}
  ;
}
