{ ... }:
{
  flake.modules.homeManager."profiles/python" = { pkgs, lib, ... }: {
  home.packages = [
    # General python environment
    (lib.hiPrio (pkgs.python3.withPackages (ps: with ps; [ ipython ptpython pip black pyflakes isort ])))

    # LSP server
    pkgs.pyright

    pkgs.openai
    # (openai-whisper.override ({ torch = pkgs.python3.pkgs.torchWithCuda; }))
  ];
}
  ;
}
