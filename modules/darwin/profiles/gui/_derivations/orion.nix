{ config, ... }:
{
  homebrew.casks = [{
    name = "orion";
  } # Native WebKit-based browser
  ];

  # Post-user activation script is run directly after homebrew activation
  system.activationScripts.orionDebugMenu.text = ''
    # Enable Orion debug menu
    sudo -u ${config.system.primaryUser} defaults write com.kagi.kagimacOS DebugMenu 1
  '';
}
