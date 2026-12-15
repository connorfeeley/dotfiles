# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause

{ ... }:
{
  flake.modules.darwin."profiles/homebrew" = { config, lib, pkgs, ... }:

    let
      inherit (config.dotfiles.guardian) username;
      inherit (config.home-manager.users.${username}.services.gpg-agent) pinentryFlavor;
      inherit (config.home-manager.users.${username}.xdg) configHome;
    in
    {
      config = {
        # Homebrew keeps tap trust (`brew trust`) in $XDG_CONFIG_HOME/homebrew/trust.json,
        # falling back to ~/.homebrew/trust.json when XDG_CONFIG_HOME is unset. The
        # nix-darwin activation runs `brew bundle` under `sudo --user`, which strips
        # XDG_CONFIG_HOME, so activation would read the empty fallback and refuse
        # trusted third-party taps. The system brew.env is read before brew resolves
        # the user config dir, so pin it there.
        environment.etc."homebrew/brew.env".text = ''
          HOMEBREW_XDG_CONFIG_HOME=${configHome}
        '';

        homebrew.taps = [
          { name = "FelixKratz/formulae"; }
          { name = "jorgelbg/tap"; } # pinentry-touchid
          { name = "homebrew/services"; } # 'brew services' command
          { name = "apple/homebrew-apple"; } # game porting toolkit
          { name = "d12frosted/emacs-plus"; }
          { name = "railwaycat/emacsmacport"; }
          { name = "RayZolo/homebrew-tap"; }
        ];

        homebrew.brews = [
          (lib.mkIf (pinentryFlavor == "mac" || pinentryFlavor == "touchid") {
            # 'pinentry-mac' or 'pinentry-touchid' ('-touchid' is exclusive with '-mac')
            # Both provide a GUI, despite neither being a cask.
            name = "pinentry-${pinentryFlavor}";

            # First time setup (pinentry-mac):
            # defaults write org.gpgtools.common UseKeychain -bool yes
            # gpgconf --kill gpg-agent
            # echo 1234 | gpg -as -
            # (check 'Save in Keychain' box in prompt)
            # (Select 'Always Allow' if prompted)
            #
            # If using pinentry-touchid, first set pinentryFlavor to "mac", switch system config,
            # follow pinentry-mac instructions, set pinentryFlavor to "touchid", switch system config,
            # then run:
            # gpgconf --kill gpg-agent
            # defaults write org.gpgtools.common DisableKeychain -bool yes
          })

          { name = "samba"; }
          { name = "freerdp"; }
          # Broken
          # { name = "alerter"; } # like notify-send but for darwin
          { name = "postgresql@16"; }
          { name = "wordnet"; } # for doom emacs 'lookup'
          # { name = "emacs-plus@29"; args = [ "with-dbus" "with-xwidgets"  "with-native-comp" "with-poll" ]; link = true; } # emacs-plus
          { name = "emacs-mac"; args = [ "with-starter" "with-librsvg" "with-dbus" "with-mac-metal" "with-xwidgets" "with-native-comp" ]; link = true; } # macport
          { name = "ghcup"; }
          { name = "yarn"; }
          { name = "tesseract"; }
        ];

        homebrew.casks = [
          { name = "visual-studio-code"; }
          { name = "utm@beta"; } # QEMU GUI with virtualisation support
          # { name = "barrier"; } # Poor man's KVM
          { name = "swiftbar"; } # Tweak the menu bar
          # { name = "hiddenbar"; } # Hide/toggle menu bar icon visibility
          { name = "rectangle"; } # Resize windows with keyboard shortcuts and snap areas
          { name = "raycast"; } # Better search popup
          # { name = "bluesnooze"; } # Sleeping Mac = Bluetooth off
          { name = "docker-desktop"; }
          { name = "firefox"; }
          { name = "microsoft-teams"; }
          { name = "microsoft-outlook"; }
          { name = "private-internet-access"; }
          { name = "vlc"; }
          { name = "lulu"; }
          { name = "wireshark-app"; }
          { name = "steam"; }
          { name = "curseforge"; }
          { name = "minecraft"; }
          { name = "feed-the-beast"; }
          { name = "spotify"; }
          { name = "deluge"; }
          { name = "discord"; }
          { name = "etcher"; }
          { name = "gimp"; }
          { name = "zoom"; }
          { name = "calibre"; }
          { name = "sloth"; }
          { name = "talon"; }
          { name = "handbrake-app"; }
          { name = "transmission"; }
          { name = "db-browser-for-sqlite"; }
          { name = "launchcontrol"; }
          { name = "backuploupe"; }
          { name = "timemachineeditor"; } # start backups in Time Machine at particular times
          { name = "disk-inventory-x"; } # disk usage analyzer
          { name = "trader-workstation"; } # Interactive Brokers TWS
          { name = "microsoft-remote-desktop"; }
          { name = "pgadmin4"; }
          { name = "obs"; }
          { name = "stats"; }
          { name = "x2goclient"; }
          { name = "anki"; }
          { name = "teamviewer"; }
          { name = "arc"; } # browser
          { name = "qflipper"; } # flipper zero
          { name = "cirrus"; } # iCloud debugger
          { name = "element"; } # Matrix client

          # LibreOffice
          { name = "libreoffice"; }
          { name = "libreoffice-language-pack"; }

          { name = "whisky"; } # Games on MacOS

          { name = "notunes"; } # Prevent Apple Music from launching

          { name = "bartender"; }

          { name = "krita"; } # Image editor that isn't GIMP

          { name = "parallels@18"; }

          { name = "moonlight"; } # Stream games remotely (Sunshine client)

          { name = "dbeaver-community"; } # Database explorer

          { name = "karabiner-elements"; }

          { name = "pyfa"; } # Eve Online fitting tool
          { name = "claude-code"; }
          { name = "codex"; }
          { name = "antigravity"; }
          { name = "antigravity-cli"; }
          { name = "rayzolo/tap/eveguru"; }
        ];

        homebrew.masApps = {
          "Developer" = 640199958;
          #"Xcode" = 497799835;

          "Keynote" = 409183694;
          "Numbers" = 409203825;
          "Pages" = 409201541;

          "Bitwarden" = 1352778147; # MAS version can integrate w/ FF for biometrics

          "Steam Link" = 1246969117;

          "Apple Configurator" = 1037126344;

          # Live broadcasts of the legislature of the province of Ontario, Canada.
          # NOTE: This is an iPad app, which 'mas' doesn't seem to handle correctly.
          # "Parlance" = 1520014900;
        };
      };
    };
}
