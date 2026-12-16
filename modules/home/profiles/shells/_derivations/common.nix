{ lib, pkgs, ... }:
let
  inherit (pkgs.stdenv.hostPlatform) isLinux;

  stderred-wrapper = pkgs.writeShellApplication {
    name = "stderred";
    runtimeInputs = with pkgs; [ stderred ];
    text = ''
      # Export LD_PRELOAD with stderred hooks
      export LD_PRELOAD="${pkgs.stderred}/lib/libstderred.so''${LD_PRELOAD:+:$LD_PRELOAD}"

      # Run command
      "$@"
    '';
  };
in
{
  imports = [ ./fzf.nix ./starship.nix ];

  home.packages = [
    pkgs.emacsPackages.vterm
  ] ++ lib.optionals isLinux [
    stderred-wrapper # Highlight stderr in red
  ];

  programs.bashmount = lib.mkIf isLinux { enable = true; };

  programs.zoxide = {
    enable = true;
    enableBashIntegration = true;
    enableZshIntegration = true;
  };
}
