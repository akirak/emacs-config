# SPDX-License-Identifier: MIT
{
  delib,
  pkgs,
  host,
  ...
}:
delib.module {
  name = "agent-plugins.visual-explainer";

  options =
    with delib;
    moduleOptions {
      enable = boolOption host.codingFeatured;

      src = pathOption pkgs.agent-plugins.visual-explainer;
    };

  myconfig.ifEnabled =
    { cfg, ... }:
    {
      agent-plugins.sources.visual-explainer = {
        path = cfg.src + "/plugins/visual-explainer";
        default = false;
      };
    };
}
