{ ... }:
{
  flake.modules.homeManager."profiles/secrets/common" = { osConfig, config, lib, ... }:
let inherit (config.lib) dotfiles;
in {
  home.sessionVariables.AGENIX_ROOT = "${dotfiles.fsPath}/secrets";

  # Bitwarden CLI
  programs.rbw.enable = true;
}
  ;
}
