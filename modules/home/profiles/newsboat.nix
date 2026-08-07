{ ... }:
{
  flake.modules.homeManager."profiles/newsboat" = { ... }: {
  programs.newsboat = {
    enable = true;
    autoReload = true;
  };
}
  ;
}
