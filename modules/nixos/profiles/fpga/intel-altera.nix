{ ... }:
{
  flake.modules.nixos."profiles/fpga/intel-altera" = { pkgs, ... }:

{
  environment.systemPackages =
    [
      # pkgs.quartus-prime-lite
    ];
}
  ;
}
