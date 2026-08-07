{ ... }:
{
  # Kept as a path reference: reachable via more than one route on some hosts
  # (nixos workstation and darwin MacBook-Pro each import it directly *and*
  # transitively through their own "nixosModules.<host>" wrapper).
  # Route-multiplicity, not sibling avoidance; see
  # modules/global/lib-system.nix for the full mechanism and the
  # `_multi-route/` allowlist rationale.
  flake.modules.generic."profiles/core" = ./_multi-route/profiles-core.nix;
}
