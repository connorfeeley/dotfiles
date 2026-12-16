{ ... }:
{
  flake.modules.homeManager."profiles/yubikey" = { pkgs, ... }:
{
  home.packages = with pkgs; [
    yubikey-manager
    yubikey-personalization
  ];

  programs.gpg.scdaemonSettings = {
    disable-ccid = true;
    # Maybe not necessary: only mention is in DrDuh guide for Windows
    reader-port = "Yubico Yubi";
  };

  services.gpg-agent.enableScDaemon = true;
}
  ;
}
