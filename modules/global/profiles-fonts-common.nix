{ ... }:
{
  flake.modules.generic."profiles/fonts/common" = { lib, pkgs, ... }:
    let inherit (pkgs.stdenv.hostPlatform) isLinux;
    in lib.mkMerge [
      {
        environment.systemPackages = lib.optionals isLinux [ pkgs.font-manager ];

        fonts.packages = (with pkgs; [
          b612
          barlow
          emacs-all-the-icons-fonts
          # symbola
          fira
          ibm-plex
          inter
          jost
          public-sans
          julia-mono
          merriweather
          alegreya

          # noto-fonts
          # noto-fonts-cjk
          # noto-fonts-emoji

          nerd-fonts.symbols-only

          font-awesome

          fira-code
          fira-code-symbols
          open-sans
          jetbrains-mono

          iosevka-bin
        ]) ++ (lib.optionals isLinux (with pkgs; [
          corefonts
          inconsolata
          liberation_ttf
          dejavu_fonts
          bakoma_ttf
          gentium
          ubuntu-classic
          terminus_font
          siji
        ]));
      }
      (lib.mkIf isLinux {
        fonts.fontDir.enable = true;
      })
    ];
}
