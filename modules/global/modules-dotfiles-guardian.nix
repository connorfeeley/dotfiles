{ ... }:
{
  flake.modules.generic."modules/dotfiles/guardian" = { options, config, lib, pkgs, ... }:
    let
      inherit (lib.types) nullOr str;

      cfg = config.dotfiles.guardian;
    in
    {
      options.dotfiles.guardian = {
        enable = lib.mkEnableOption
          "Whether to designate a guardian user for this system.";
        username = lib.mkOption {
          type = nullOr str;
          default = null;
          description = ''
            Name of the guardian user. Must be an existing non-system user.
          '';
        };
        user = lib.mkOption {
          type = lib.types.unspecified;
          readOnly = true;
        };
        autoLogin = lib.mkEnableOption "Whether to log the guardian user in automatically.";
      };
      config = lib.mkIf cfg.enable (lib.mkMerge [
        {
          assertions = [
            {
              assertion = cfg.username != null && (config.users.users ? ${cfg.username});
              message = "dotfiles.guardian.username must name an existing user in users.users.";
            }
          ];
          dotfiles.guardian.user = config.users.users.${cfg.username};
        }
        (lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
          users.groups."wheel".members = [ cfg.username ];
        })
      ]);
    };
}
