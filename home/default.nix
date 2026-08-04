{ self, inputs, ... }:
let
  inherit (inputs)
    nix-colors nixos-vscode-server nix-index-database
    sops-nix;
  inherit (import ../lib/importers.nix { inherit (inputs.nixpkgs) lib; }) importExportableModules;

  homeModules = importExportableModules ./modules;

  inherit (self.collective) hmArgs;

  defaultProfiles =  [ hmArgs.profiles.core ];
in
{
  imports = [ homeModules ];
  modules = defaultProfiles ++ [
    sops-nix.homeManagerModules.sops
    nix-colors.homeManagerModule
    nixos-vscode-server.nixosModules.home
    nix-index-database.homeModules.nix-index
    (_: { imports = [ ../lib/home ]; })
  ];

  users = {
    "cfeeley@cfeeley-laptop" =
      let name = "cfeeley";
      in hmArgs: {
        imports =
          (with hmArgs.roles; hmArgs.lib.flatten [ shell developer emacs-config graphical server trusted webdev fpgadev linux ]) ++
          (with hmArgs.profiles; [ shells.fish desktop.vnc ]);
        home = {
          username = hmArgs.lib.mkForce name;
          homeDirectory = hmArgs.lib.mkForce "/home/${name}";
          stateVersion = "22.05";
        };
      };
  };
}
