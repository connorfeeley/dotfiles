{ ... }:
{
  flake.modules.homeManager."profiles/gpg" = { config, lib, pkgs, ... }:
let inherit (config.lib.dotfiles.whoami) pgpPublicKey pgpKeygrip;
in lib.mkIf ("" != pgpPublicKey) {
  home.sessionVariables.DOTFILES_PGP_KEY = pgpPublicKey;

  home.packages = with pkgs; [
    gnupg
    gpgme

    (writeShellScriptBin "gpg-agent-restart" ''
      pkill gpg-agent ; pkill ssh-agent ; pkill pinentry ; eval $(gpg-agent --daemon --enable-ssh-support)
    '')
  ];

  services.gpg-agent = {
    enable = true;
    enableSshSupport = true;
    sshKeys = [ pgpKeygrip ];

    enableExtraSocket = true;

    enableZshIntegration = true;

    verbose = true;

    grabKeyboardAndMouse = true;

    allowPresetPassphrase = true;

    # 16 hour cache timeout
    defaultCacheTtl = 16 * 60 * 60;
    defaultCacheTtlSsh = 16 * 60 * 60;
    maxCacheTtl = 24 * 60 * 60;
    maxCacheTtlSsh = 24 * 60 * 60;

    extraConfig = ''
      allow-emacs-pinentry
      allow-loopback-pinentry
    '';
  };

  programs.gpg = {
    enable = true;

    mutableKeys = true;
    mutableTrust = false;

    publicKeys = [{
      # NOTE(phase06): depth-adjusted for the modules/home/profiles/ move (one
      # level deeper than home/profiles/); asserted per charter item 19/20
      # (the results-05-darwin.md secretsDir incident) so a future move fails
      # loudly at eval time instead of dangling silently.
      source = let secretsDir = ../../../secrets; in assert builtins.pathExists secretsDir; secretsDir + "/gpg-${pgpPublicKey}.txt";
      trust = "ultimate";
    }];

    # https://github.com/drduh/config/blob/master/gpg.conf
    # https://www.gnupg.org/documentation/manuals/gnupg/GPG-Configuration-Options.html
    # https://www.gnupg.org/documentation/manuals/gnupg/GPG-Esoteric-Options.html
    settings = {
      # Keyserver URL
      keyserver = "hkps://keys.openpgp.org";
      # keyserver hkps://keyserver.ubuntu.com:443
      # keyserver hkps://hkps.pool.sks-keyservers.net
      # keyserver hkps://pgp.ocf.berkeley.edu
    };
  };
}
  ;
}
