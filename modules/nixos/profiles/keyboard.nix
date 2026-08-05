{ ... }:
{
  flake.modules.nixos."profiles/keyboard" = { pkgs, ... }: {
  hardware.keyboard.zsa.enable = true;
  environment.systemPackages = with pkgs; [ wally-cli ];
}
  ;
}
