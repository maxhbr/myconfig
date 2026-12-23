# Update the nxp-linkserver installer on new NXP releases

`pkgs/nxp-linkserver/default.nix` builds NXP LinkServer from the
official installer `LinkServer_<version>.x86_64.deb.bin`. NXP gates the
download behind an nxp.com login
(`https://www.nxp.com/.../linkserver-for-microcontrollers:LINKERSERVER`),
so it cannot be fetched by a builder. Two mechanisms provide the file:

- Preferred: pass the `installer` argument to the callPackage with a
  path to a pre-downloaded copy of the installer (e.g. via a
  `nixpkgs.overlays` entry that overrides `pkgs.nxp-linkserver` with
  `nxp-linkserver.override { installer = /path/to/…deb.bin; }`).
- Fallback for building without such an overlay: `requireFile` with
  the pinned sha256. After downloading the matching version manually,
  make it available once via
  `nix store add-file LinkServer_<version>.x86_64.deb.bin`.

## What to do on a new release

- [ ] Update `version` in `pkgs/nxp-linkserver/default.nix` and the
      file name in the `requireFile` block; the installer file name
      embeds the version.
- [ ] Replace the `requireFile` sha256 with the hash of the new file
      (`nix hash file LinkServer_<version>.x86_64.deb.bin`, keep the
      base32/nix32 format).
- [ ] If NXP changed the .deb layout inside the makeself archive,
      adjust `unpackPhase`/`installPhase` accordingly.

## Verification

`nix build` of the package must succeed, `<out>/bin/LinkServer --help`
must print the CLI usage, and `<out>/etc/udev/rules.d/` must contain
the LinkServer probe rules.
