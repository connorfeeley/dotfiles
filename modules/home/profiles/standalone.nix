{ ... }:
{
  flake.modules.homeManager."profiles/standalone" = { ... }: { programs.home-manager.enable = true; }
  ;
}
