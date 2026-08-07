{ config, ... }:
let
  inherit (config.flake.modules) homeManager;
in
{
  flake.modules.homeManager = {
    ###: --- roles ---------------------------------------------------------------

    # SSH and shells
    "roles/shell" = {
      imports = [
        homeManager."profiles/shells/zsh"
        homeManager."profiles/shells/fish"
        homeManager."profiles/shells/bash"
        homeManager."profiles/shells/nushell"
        homeManager."profiles/ssh"
      ];
    };

    # beep boop
    #
    # "profiles/shells/zsh", "profiles/shells/bash", "profiles/shells/fish" and
    # "profiles/ssh" are deliberately not repeated here: "roles/workstation"
    # composes this role after "roles/shell", which already provides them, and
    # a deferredModule reference carries no path-based key to dedup a second
    # listing the way `collective`'s raw paths used to (see
    # results-06-home.md's duplicate-reference scan for the full account).
    "roles/developer" = {
      imports = [
        homeManager."profiles/direnv"
        homeManager."profiles/vim"
        # homeManager."profiles/jetbrains"
        homeManager."profiles/git"
        homeManager."profiles/kitty"
        homeManager."profiles/ops" # nixops
        homeManager."profiles/development/navi"
        homeManager."profiles/development/tools"
        homeManager."profiles/development/vscode"
        homeManager."profiles/python"
        homeManager."profiles/virtualisation/common"
        homeManager."profiles/ranger"
        homeManager."profiles/tealdeer"
      ];
    };

    # "profiles/direnv" and "profiles/git" are already provided by
    # "roles/developer", which "roles/workstation" always composes alongside
    # this role; see the "roles/developer" note above.
    "roles/emacs-config" = {
      imports = [ homeManager."profiles/emacs" ];
    };

    # Desktop packages
    "roles/graphical" = {
      imports = [
        homeManager."profiles/desktop/common"
        homeManager."profiles/desktop/gnome"
        homeManager."profiles/desktop/gui"
        homeManager."profiles/desktop/word-processing"
        homeManager."profiles/firefox"
        homeManager."profiles/keyboard"
        homeManager."profiles/misc"
        homeManager."profiles/themes"
      ];
    };

    # Slightly more frivolous packages
    #
    # "profiles/shells/fish" (already in "roles/shell") and "profiles/misc"
    # (already in "roles/graphical") are deliberately not repeated here; see
    # the "roles/developer" note above.
    "roles/personalised" = {
      imports = [
        homeManager."profiles/newsboat"
        homeManager."profiles/obs-studio"
        homeManager."profiles/spotify"
        homeManager."profiles/zotero"
        homeManager."profiles/mpv"
        homeManager."profiles/media"
      ];
    };

    # Someone else's computer
    "roles/server" = {
      imports = [ homeManager."profiles/ssh" ];
    };

    # If I told you then I'd have to kill you
    "roles/trusted" = {
      imports = [
        homeManager."profiles/gpg"
        homeManager."profiles/gpg-unlock"
        homeManager."profiles/mail"
        homeManager."profiles/secrets/common"
        homeManager."profiles/secrets/password-store"
        homeManager."profiles/yubikey"
        homeManager."profiles/ledger"
      ];
    };

    # Web development :(
    "roles/webdev" = {
      imports = [
        homeManager."profiles/aws"
        # homeManager."profiles/nodejs"
      ];
    };

    # ∨ ¬ ∧
    "roles/fpgadev" = {
      imports = [ homeManager."profiles/development/xilinx" ];
    };

    # Tools for network diagnostics, information gathering, reverse engineering, etc.
    "roles/security" = {
      imports = [ homeManager."profiles/security-tools" ];
    };

    # OS-specific: Linux-only
    "roles/linux" = {
      imports = [
        homeManager."profiles/nixos/rofi"
        homeManager."profiles/nixos/development/tools"
        homeManager."profiles/virtualisation/docker"
      ];
    };

    # OS-specific: MacOS
    "roles/macos" = {
      imports = [
        homeManager."profiles/virtualisation/docker"
        homeManager."profiles/darwin/search"
        # homeManager."profiles/darwin/dock-apps"
      ];
    };

    ###: --- meta-roles ----------------------------------------------------------
    "roles/workstation" = {
      imports = [
        homeManager."roles/shell"
        homeManager."roles/developer"
        homeManager."roles/graphical"
        homeManager."roles/trusted"
        homeManager."roles/webdev"
        homeManager."roles/fpgadev"
        homeManager."roles/security"
      ];
    };
  };
}
