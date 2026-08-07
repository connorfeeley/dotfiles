{ ... }:
{
  # Kept as a path reference: reachable via more than one route on some hosts
  # (nixos workstation and proxmox-builder both import it directly *and*
  # transitively through "modules/cache"). Route-multiplicity, not sibling
  # avoidance; see modules/global/lib-system.nix for the full mechanism and
  # the `_multi-route/` allowlist rationale.
  flake.modules.generic."modules/nix/caches" = ./_multi-route/modules-nix-caches.nix;
}
