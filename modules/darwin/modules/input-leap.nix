{ ... }:
{
  flake.modules.darwin."modules/input-leap" = { config, lib, pkgs, ... }:

    let
      cfg = config.services.input-leap;
    in
    {
      options = {
        services.input-leap.enable = lib.mkEnableOption
          "Enable Input Leap to share keyboard and mouse between computers";

        services.input-leap.client = {
          enable = lib.mkEnableOption "Autostart Input Leap client daemon.";
          serverAddress = lib.mkOption {
            type = lib.types.str;
            description = lib.mdDoc ''
              The server address is of the form: [hostname][:port].  The
              hostname must be the address or hostname of the server.  The
              port overrides the default port, 24800.
            '';
          };
        };

        services.input-leap.server = {
          enable = lib.mkEnableOption "Autostart Input Leap server daemon.";
          configFile = lib.mkOption {
            description = "Path to the Input Leap server configuration file.";
            type = lib.types.path;
            example = "/Users/me/.config/input-leap/input-leap.conf";
          };
        };
      };

      config = lib.mkIf cfg.enable {
        environment.systemPackages = [ pkgs.input-leap ];

        launchd.user.agents = {
          input-leap-client = lib.mkIf cfg.client.enable {
            serviceConfig = {
              ProgramArguments = [
                "${pkgs.input-leap}/bin/input-leapc"
                "--no-daemon"
                cfg.client.serverAddress
              ];
              Label = "org.debauchee.com.input-leapc";
              OnDemand = false;
              RunAtLoad = true;
            };
          };
          input-leap-server = lib.mkIf cfg.server.enable {
            serviceConfig = {
              ProgramArguments = [
                "${pkgs.input-leap}/bin/input-leaps"
                "--no-daemon"
                "--config"
                cfg.server.configFile
              ];
              Label = "org.debauchee.com.input-leaps";
              OnDemand = false;
              RunAtLoad = true;
            };
          };
        };
      };
    };
}
