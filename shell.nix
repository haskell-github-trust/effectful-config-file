{
  pkgs ? import (fetchTarball {
    url = "https://github.com/NixOS/nixpkgs/archive/478c8314389ef60a6286b825d8ab363ab62f73bd.tar.gz";
    sha256 = "0bbh1j40p71hp1z3n9857zy0hdf5m4q2xnlml139xc7kks5xrjp6";
  }) { },
}:
let
  # must match the secretspec extra-dep in stack.yaml
  libsecretspec = pkgs.rustPlatform.buildRustPackage rec {
    pname = "libsecretspec";
    version = "0.21.1";
    src = pkgs.fetchFromGitHub {
      owner = "cachix";
      repo = "secretspec";
      rev = "v${version}";
      hash = "sha256-8OC1WS8VWTSwUJlT/qWx9CCPmO90G2OWJxEKZGUgXqM=";
    };
    cargoHash = "sha256-48k3UKeT8qjRRLrf5yqmxULIynD6FgXiW063VEoTqmU=";
    nativeBuildInputs = with pkgs; [ cargo-c pkg-config ];
    buildInputs = with pkgs; [ dbus openssl ];
    buildPhase = ''
      runHook preBuild
      cargo cinstall -p libsecretspec --release --frozen \
        --library-type staticlib \
        --prefix "$out" \
        --libdir lib \
        --pkgconfigdir lib/pkgconfig
      runHook postBuild
    '';
    doCheck = false;
    installPhase = "true";
  };
in
pkgs.mkShell {
  # nix GHC (used via stack --system-ghc) must match the stack.yaml resolver;
  # stack's own GHC is built against the host glibc and breaks with nix libs
  # no stack: a second stack build clashes with the user's on stack's sqlite cache schema
  packages = with pkgs; [
    haskell.compiler.ghc9124
    pkg-config
    libsecretspec
    zlib
  ];
  # appended last by the cc wrapper: overrides a global -fuse-ld=mold, which fails on nix GHC libs
  NIX_CFLAGS_LINK = "-fuse-ld=bfd";
}
