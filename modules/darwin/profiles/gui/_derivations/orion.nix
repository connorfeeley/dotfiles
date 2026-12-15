{ self', config, lib, ... }:
let
  # Selector flag for Orion package source: homebrew vs flake package
  fromBrew = true;
in
{
  ###
  ### From flake packages
  ###
  environment.systemPackages = lib.optionals (!fromBrew) [
    self'.packages.orion-browser
  ];

  ###
  ### From homebrew
  ###
  homebrew.casks = lib.mkIf fromBrew [{
    name = "orion";
  } # Native WebKit-based browser
  ];

  # Post-user activation script is run directly after homebrew activation
  system.activationScripts.orionDebugMenu.text = ''
    # Enable Orion debug menu
    sudo -u ${config.system.primaryUser} defaults write com.kagi.kagimacOS DebugMenu 1
  '';
}
