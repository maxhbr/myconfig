# Fill in the real sha256 for the nxp-linkserver requireFile source

## What is missing

`pkgs/nxp-linkserver/default.nix` builds NXP LinkServer from the
official installer `LinkServer_25.12.83.x86_64.deb.bin`. NXP gates the
download behind an nxp.com login
(`https://www.nxp.com/.../linkserver-for-microcontrollers:LINKERSERVER`),
so it cannot be fetched by a builder and uses `requireFile` with a
placeholder `sha256 = lib.fakeSha256;`. Until the real hash is filled
in, building the package (and any host with
`myconfig.dev.embedded.enable = true`, i.e. `thing`) fails with a
requireFile hash mismatch.

## What to do

- [ ] Log in at nxp.com and download the LinkServer for Linux x86_64
      installer (current version: 25.12.83).
- [ ] Compute the hash:
      `nix hash file LinkServer_25.12.83.x86_64.deb.bin`
- [ ] Replace `sha256 = lib.fakeSha256;` in
      `pkgs/nxp-linkserver/default.nix` with the output (base32 or
      `sha256-...` SRI form), and update `version` if NXP shipped a
      newer one.
- [ ] Make the file available to the store once:
      `nix store add-file LinkServer_25.12.83.x86_64.deb.bin`
      (or place it in a path `requireFile` suggests).
- [ ] Verify:
      `nix build .#nixosConfigurations.test-thing.config.home-manager.users.mhuber.home.packages`
      or simply build the host and run `LinkServer --help`.
- [ ] If NXP changed the .deb layout inside the makeself archive,
      adjust `unpackPhase`/`installPhase` accordingly.

## Verification

`nix eval --raw .#nixosConfigurations.test-thing.config.system.build.toplevel.drvPath`
must keep evaluating; `nix build` of the package must succeed once the
hash is correct.
