{ pkgs ? import <nixpkgs> {} }:
let
  my-python-packages = p: with p; [
    httpx
    trio
    psutil
    # httpcore uses sniffio to detect the async library when it is installed, which is much faster than without it
    sniffio
  ];
  my-python = pkgs.python3.withPackages my-python-packages;
in my-python.env
