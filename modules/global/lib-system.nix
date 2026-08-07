{ ... }:
{
  # Kept as a path reference rather than an inlined body: not a sibling-
  # landmine case (that's what `_derivations/` means; see the Phase 7
  # termination allowlist), but a *route-multiplicity* case: "lib/system" is
  # reachable via more than one route on some hosts (e.g. nixos workstation
  # imports it directly *and* transitively through "profiles/core", whose own
  # internal reference is a path to this exact file). nixpkgs' module loader
  # keys nested `imports` by `toString path` only when the value stays a
  # path; an inlined literal function has no such key, so a name reachable
  # via two routes genuinely double-applies once inlined (proven: inlining
  # "modules/nix/caches" this way threw "option already declared" on
  # workstation and proxmox-builder). `_multi-route/` is the allowlist entry
  # for this distinct reason. See results-05-darwin.md for the full
  # derivation and the rejected alternative (an explicit `key` on the
  # inlined literal, which passed both tests run but was not adopted:
  # non-uniform traversal depth for only these names, the advisor's call).
  flake.modules.generic."lib/system" = ./_multi-route/lib-system.nix;
}
