{
  delib,
  pkgs,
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
    {
      home.packages = [
        cfg.package
      ];
    };
}
