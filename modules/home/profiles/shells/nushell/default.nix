{ ... }:
{
  flake.modules.homeManager."profiles/shells/nushell" = { pkgs, ... }: {
  home.packages = [
    pkgs.jc # convert output of popular CLI tools to JSON
  ];
  programs.nushell = {
    enable = true;
    loadSessionVariables = true;
    configFile.text = ''
      $env.config = {
        rm: { always_trash: true }
        completions: { algorithm: "fuzzy" }
        show_banner: true

        filesize: { unit: "metric" }
        table: { mode: "rounded" }
        ls: { use_ls_colors: true }

        hooks: {
          pre_prompt: [{ ||
            if (which direnv | is-empty) { return }
            direnv export json | from json | default {} | load-env
          }]
        }
      }
    '';
  };
}
  ;
}
