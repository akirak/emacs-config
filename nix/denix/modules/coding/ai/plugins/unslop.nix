# SPDX-License-Identifier: MIT
{
  delib,
  pkgs,
  host,
  ...
}:
delib.module {
  name = "agent-plugins.unslop";

  options =
    with delib;
    moduleOptions {
      enable = boolOption host.codingFeatured;

      src = pathOption pkgs.agent-plugins.unslop;
    };

  myconfig.ifEnabled =
    { cfg, ... }:
    {
      agent-plugins.sources.unslop = {
        path = cfg.src;
        default = false;
      };
    };
}
