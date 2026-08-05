{ ... }:
{
  flake.modules.nixos."profiles/printers-scanners" = { pkgs, ... }: {
  # Enable CUPS to print documents.
  services.printing.enable = true;
  services.printing.drivers = with pkgs; [ gutenprint ];
}
  ;
}
