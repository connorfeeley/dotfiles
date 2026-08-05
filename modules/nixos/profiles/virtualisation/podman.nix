{ ... }:
{
  flake.modules.nixos."profiles/virtualisation/podman" = { config, pkgs, lib, ... }:
let inherit (config.dotfiles) guardian;
    docker-client = config.virtualisation.docker.package.override { clientOnly = true; };
in {
  environment.systemPackages = [
    # Do install the docker CLI to talk to podman.
    # Not needed when virtualisation.docker.enable = true;
    docker-client
  ];

  virtualisation.oci-containers.backend = "podman";
  virtualisation.containers.storage.settings = lib.mkIf config.boot.supportedFilesystems.zfs { storage.driver = "zfs"; };

  virtualisation.podman = {
    enable = true;
    dockerCompat = !config.virtualisation.docker.enable;
    dockerSocket.enable = !config.virtualisation.docker.enable;
    defaultNetwork.settings.dns_enabled = true;

    # Allow remote access
    networkSocket.enable = false;
    networkSocket.server = "ghostunnel";
    networkSocket.tls.key = "/etc/ssl/server-key.pem";
    networkSocket.tls.cacert = "/etc/ssl/ca-cert.pem";
    networkSocket.tls.cert = "/etc/ssl/server-cert.pem";

    # ZFS storage backend
    extraPackages = [ pkgs.zfs ];

  };
  users.extraUsers.${guardian.username}.extraGroups = [ "podman" ];
}
  ;
}
