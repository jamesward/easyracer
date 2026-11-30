# JRuby on JDK 25: on JDK 21 (nixpkgs' default for JRuby), blocking socket I/O pins virtual threads to at most
# 256 carrier threads, so scenario 3 can't open its 10,000 connections
{ pkgs ? import <nixpkgs> { } }:

pkgs.mkShell {
  packages = [ (pkgs.jruby.override { jre = pkgs.jdk25; }) ];
}
