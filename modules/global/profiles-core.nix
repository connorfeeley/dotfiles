{ ... }:
{
  # EXPERIMENT (task #11): explicit `key` instead of a path reference, to
  # test whether it reproduces path-typed dedup for a route-multiplicity
  # name. See results-05-darwin.md for the scope this result licenses.
  flake.modules.generic."profiles/core" = {
    key = "flake.modules.generic.\"profiles/core\"";
    imports = [ (import ./_multi-route/profiles-core.nix) ];
  };
}
