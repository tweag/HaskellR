let
  # NixOS/nixpkgs nixos-26.11 release branch on 2026-12-17
  rev = "1a164748c5d5451df848db85587cb879247d700a";
  sha256 = "sha256-SLcNXthx/POOy9VnQ0bF5uYRz3e6WL+MZzaslFSGesA=";
in
import (
  fetchTarball {
    inherit sha256;
    url = "https://github.com/NixOS/nixpkgs/archive/${rev}.tar.gz";
  }
)
