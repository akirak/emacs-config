{
  delib,
  pkgs,
  host,
  ...
}:
delib.module {
  name = "agent-plugins.pstack";

  options =
    with delib;
    moduleOptions {
      enable = boolOption host.codingFeatured;

      src = pathOption pkgs.agent-plugins.pstack-claude;
    };

  myconfig.ifEnabled =
    { cfg, ... }:
    {
      agent-plugins.sources.pstack = {
        path = cfg.src + "/plugins/pstack";
        default = false;
      };
    };
}
