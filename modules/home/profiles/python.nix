{ ... }:
{
  flake.modules.homeManager."profiles/python" = { pkgs, lib, ... }: {
  home.packages = [
    # General python environment
    (lib.hiPrio (pkgs.python3.withPackages (ps: with ps; [ ipython ptpython pip black pyflakes isort openai ])))

    # LSP server
    pkgs.pyright

    # (openai-whisper.override ({ torch = pkgs.python3.pkgs.torchWithCuda; }))
  ];
}
  ;
}
