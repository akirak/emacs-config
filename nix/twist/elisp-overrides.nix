# Copyright (C) 2022-2026 Akira Komamura
# SPDX-License-Identifier: MIT

{
  pkgs,
}:
_eself: esuper:
builtins.intersectAttrs esuper {
  akirak = esuper.akirak.overrideAttrs (_old: {
    # The libraries are improperly packaged, so disable byte-compilation for now.
    dontByteCompile = true;
  });

  emacsql-sqlite = esuper.emacsql-sqlite.overrideAttrs (old: {
    buildInputs = old.buildInputs ++ [ pkgs.sqlite ];

    postBuild = ''
      cd sqlite
      make
      cd ..
    '';
  });

  diff-hl = esuper.diff-hl.overrideAttrs (_old: {
    patches = [
      ./patches/diff-hl/remove-bindings.patch
    ];
  });
}
