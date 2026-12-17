{
  pkgs ? import ./nixpkgs.nix { },
  ghcAttr ? "ghc9124",
}:
let
  inherit (pkgs)
    cabal-install
    fetchpatch
    fetchurl
    haskell
    python3
    cacert
    rPackages
    rWrapper
    stdenv
    zeromq
    zlib
    ;

  inherit (pkgs.lib) lists strings versions;

  # Set enableStrictBarrier to true to build HaskellR against a version of R with
  # the --enable-strict-barrier configure flag enabled for better memory
  # diagnostics.
  R = pkgs.R.override { enableStrictBarrier = false; };

  rEnv = rWrapper.override {
    inherit R;
    # ggplot2 is required for ./IHaskell/examples/tutorial-ihaskell-inline-r.ipynb
    packages = with rPackages; [ ggplot2 ];
  };

  python3Env = python3.withPackages (
    ps: with ps; [
      ipython
      jupyter-client
      notebook
    ]
  );
in
(haskell.lib.buildStackProject {
  name = "HaskellR";
  ghc = pkgs.haskell.compiler.${ghcAttr};
  buildInputs = [
    cabal-install
    python3Env
    rEnv
    zeromq
    zlib
    pkgs.libsodium
  ];
  nativeBuildInputs = with pkgs; [
        pkg-config
    ];
  # nixpkgs >= 26.05 passes extraArgs through the derivation's `env`, which
  # only accepts strings. Leave it empty; the stackSetupHook appends the
  # library and include directories it discovers in buildInputs.
  extraArgs = "";
}).overrideAttrs (old: {
  # R keeps libR in $R/lib/R/lib, which is not one of the lib directories
  # exposed by lib.makeLibraryPath for buildInputs. Add it explicitly so that
  # linking and running tests inside the shell can find libR.
  env = old.env // {
    LD_LIBRARY_PATH = "${R}/lib/R/lib:${old.env.LD_LIBRARY_PATH}";
    # Stack downloads Hackage tarballs with Haskell's TLS stack, which reads
    # SSL_CERT_FILE rather than GIT_SSL_CAINFO (set by buildStackProject).
    SSL_CERT_FILE = old.env.GIT_SSL_CAINFO;
    NIX_SSL_CERT_FILE = old.env.GIT_SSL_CAINFO;
  } // pkgs.lib.optionalAttrs stdenv.hostPlatform.isDarwin {
    # NOTE: Workaround https://ghc.haskell.org/trac/ghc/ticket/11042.
    DYLD_LIBRARY_PATH = "${R}/lib/R/lib";
  };
})
