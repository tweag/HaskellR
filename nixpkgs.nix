let
  # NixOS/Nixpkgs master on 2025-06-07
  rev = "cd648d6ea62bc0ffba91e61fcfe5e33c1e2004b1";
  sha256 = "sha256:0sk2zl1hf18fx1mj6fxdj5i70h63hb6j8xiq7fa6c0fy60pa23m6";
in
import (
  fetchTarball {
    inherit sha256;
    url = "https://github.com/NixOS/nixpkgs/archive/${rev}.tar.gz";
  }
)
