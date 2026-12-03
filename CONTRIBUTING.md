# Contributing

## Uploading to Hackage

Hackage's doc builder lacks `libsecretspec`, so docs are built and uploaded locally.

Docs are built inside a nix shell (see `shell.nix`), which provides `libsecretspec`.

1. Export a Hackage API token: `export HACKAGE_KEY=...`.
1. Upload candidates for all packages: `just candidate`, then review them on Hackage.
1. Publish: `just release`.
