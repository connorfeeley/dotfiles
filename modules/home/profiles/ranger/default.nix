{ ... }:
{
  flake.modules.homeManager."profiles/ranger" = { pkgs, ... }:
{
  home.packages = with pkgs; [ ranger ];

  xdg.configFile = {
    "ranger/rc.conf".text = builtins.replaceStrings
      [ "/nix/store/5b4030xa8c5l97pbq5n3mhy0nzlc0a3n-ranger-1.9.3" ]
      [ "${pkgs.ranger}" ]
      (builtins.readFile ./rc.conf);
    "ranger/rifle.conf".source = ./rifle.conf;
  };
}
  ;
}
