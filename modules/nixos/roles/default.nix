{ config, ... }:
let
  inherit (config.flake.modules) generic nixos;
in
{
  flake.modules.nixos = {
    "roles/graphical" = {
      imports = [
        generic."profiles/fonts/common"
        generic."profiles/networking/ssh-host"
        generic."profiles/secrets"

        nixos."profiles/desktop/common"
        nixos."profiles/desktop/ddc-monitor-control"
        nixos."profiles/video"
        nixos."profiles/yubikey"
        nixos."profiles/networking/avahi"
      ];
    };

    "roles/server" = {
      imports = [
        generic."profiles/networking/common"
        generic."profiles/networking/tailscale"
        # "profiles/networking/ssh-host" already imported by "roles/graphical";
        # a deferredModule loses the raw-path key-based dedup a second
        # reference relied on, so it is listed in one role only.

        nixos."profiles/networking/geoip"
      ];
    };

    "roles/tangible" = {
      imports = [
        # "profiles/networking/common" and "profiles/networking/tailscale"
        # already imported by "roles/server"; see the "roles/server" note.

        nixos."profiles/bluetooth"
        nixos."profiles/networking/wifi"
        # nixos."profiles/printers-scanners"
      ];
    };

    "roles/virt" = {
      imports = [
        nixos."profiles/virtualisation/libvirtd"
        nixos."profiles/virtualisation/docker"
        nixos."profiles/virtualisation/podman"
        nixos."profiles/virtualisation/vagrant"
        # nixos."profiles/virtualisation/virtualbox"
      ];
    };

    # FIXME: fpga.xilinx pulls in nix-xilinx, which still references the renamed
    # `pkgs.buildFHSUserEnvBubblewrap` (`buildFHSEnvBubblewrap` since 26.05). Its
    # `pkgs` is bound to bare `nixpkgs.legacyPackages.*`, so an overlay alias
    # can't reach it. Re-enable after updating nix-xilinx upstream.
    "roles/fpgadev" = {
      imports = [ nixos."profiles/fpga/intel-altera" ];
    };
  };
}
