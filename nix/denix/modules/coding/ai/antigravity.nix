{
  delib,
  pkgs,
  lib,
  host,
  ...
}:
delib.module {
  name = "antigravity";

  options =
    with delib;
    moduleOptions {
      enable = boolOption host.codingFeatured;

      package = packageOption pkgs.antigravity-cli;
    };

  home.ifEnabled =
    { cfg, ... }:
    let
    in
    {
      home.packages = [
        cfg.package
      ];
    };
}
