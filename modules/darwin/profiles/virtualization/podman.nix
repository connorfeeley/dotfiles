{ ... }:
{
  flake.modules.darwin."profiles/virtualization/podman" = { ... }:
    {
      homebrew = {
        brews = [{ name = "podman"; }];
        casks = [{ name = "podman-desktop"; }];
      };
    };
}
