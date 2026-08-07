{ ... }:
{
  # Kept as a path reference: reachable via more than one route on some hosts
  # (nixos workstation imports it transitively through "nixosModules.workstation"
  # *and* through "roles/graphical"; darwin MacBook-Pro likewise through
  # "nixosModules.MacBook-Pro" *and* "roles/workstation"). Route-multiplicity,
  # not sibling avoidance; see modules/global/lib-system.nix for the full
  # mechanism and the `_multi-route/` allowlist rationale.
  flake.modules.generic."profiles/secrets" = ./_multi-route/profiles-secrets.nix;
}
