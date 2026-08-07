{ ... }:
{
  flake.modules.homeManager."profiles/direnv" = { config, lib, ... }:
let
  inherit (config.lib) dotfiles;
  configDir = dotfiles.userConfigPath + "/direnv";
in
{
  programs.direnv = {
    enable = true;
    nix-direnv.enable = true;

    # Direnv activates in
    enableBashIntegration = false;
    config = {
      global.warn_timeout =
        "10s"; # Wait 10s before warning that about long-running instances
      whitelist = {
        # Implicitly allow any direnv configurations under these paths
        prefix = [ "$HOME/dev" "$XDG_CONFIG_HOME" ];
      };
    };
    stdlib = builtins.readFile "${configDir}/direnvrc";
  };
}
  ;
}
