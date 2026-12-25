# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# NXP LinkServer — the MCUXpresso debug host daemon: launches GDB
# servers for NXP probes (MCU-Link, LPC-Link2, OpenSDA) and their
# CMSIS-DAP cores, plus `bootloader` and `winusb` subcommands. NXP
# ships it only as a login-gated makeself .deb.bin download, so the
# installer cannot be fetched by a builder. The `installer` argument
# accepts a pre-downloaded copy; when it is not supplied, requireFile
# pins the expected sha256 and asks the user to add the file to the
# store via `nix store add-file LinkServer_<version>.x86_64.deb.bin`.
# On a new NXP release: update `version` and the requireFile sha256
# (`nix hash file <new installer>`), and adjust unpackPhase/installPhase
# if the .deb layout inside the makeself archive changed.
#
# Layout inside the .deb (verified against 26.12.162): the payload
# lives in usr/local/LinkServer_<version>/; `LinkServer` there is a
# small ELF trampoline that execs dist/LinkServer, a PyInstaller
# onefile bundle (self-contained _internal/, own python). udev rules
# for the probes are in lib/udev/rules.d/85-linkserver_<version>.rules.
{
  lib,
  stdenv,
  requireFile,
  dpkg,
  autoPatchelfHook,
  makeWrapper,
  zlib,
  glib,
  gdk-pixbuf,
  bzip2,
  libusb1,
  systemd,
  cairo,
  gnutls,
  libidn2,
  libtasn1,
  fontconfig,
  freetype,
  libX11,
  libXcursor,
  libXrandr,
  libXinerama,
  libXi,
  dfu-util,
  # optional: path to a pre-downloaded LinkServer_<version>.x86_64.deb.bin
  installer ? null,
}:
stdenv.mkDerivation rec {
  pname = "nxp-linkserver";
  version = "26.12.162";

  src =
    if installer != null then
      installer
    else
      requireFile {
        name = "LinkServer_${version}.x86_64.deb.bin";
        sha256 = "19nmd7zj3115gmj0fr3hnnd4y15rslvxy335gz0xwz0l2kj8jdm7";
        url = "https://www.nxp.com/design/design-center/software/development-software/mcuxpresso-software-and-tools-/linkserver-for-microcontrollers:LINKERSERVER";
      };

  nativeBuildInputs = [
    dpkg
    autoPatchelfHook
    makeWrapper
  ];

  # The bundle carries its own python and most libs in _internal/,
  # but the deb expects the host to provide glib/gdk-pixbuf (GUI
  # wizards), bzip2 (python stdlib) and the X client libs (tkdnd).
  buildInputs = [
    stdenv.cc.cc.lib
    zlib
    bzip2
    # probe access: redlinkserv / rltool / lib{LPC,RDB}_Link.so
    libusb1
    systemd
    # glib stack expected by the bundled gdk-pixbuf loaders and the
    # GUI wizards (gnutls, tk, cairo)
    glib
    gdk-pixbuf
    cairo
    gnutls
    libidn2
    libtasn1
    fontconfig
    freetype
    libX11
    libXcursor
    libXrandr
    libXinerama
    libXi
  ];

  # The tkinterdnd2 tkdnd plugin links X libs that are only used by the
  # GUI wizards; keep the headless CLI usable without pulling all of X.
  autoPatchelfIgnoreMissingDeps = [
    "libX11*"
    "libXcursor*"
    "libXrandr*"
    "libXinerama*"
    "libXi*"
    "libxcb*"
  ];

  unpackPhase = ''
    runHook preUnpack
    # The .deb.bin is a makeself archive; extract without executing it.
    # It also carries LPCScrypt.deb and MCU-Link.deb, but only the
    # LinkServer payload is installed here.
    sh "$src" --noexec --target ./extracted
    dpkg-deb -x ./extracted/LinkServer_*.deb ./unpacked
    runHook postUnpack
  '';

  installPhase = ''
    runHook preInstall

    payloadDir=$(echo unpacked/usr/local/LinkServer_*)

    mkdir -p $out/opt/LinkServer
    mkdir -p $out/bin
    mkdir -p $out/etc/udev/rules.d

    cp -a "$payloadDir"/. $out/opt/LinkServer/

    # Bundled udev rules for the supported probes
    if [ -d "unpacked/lib/udev/rules.d" ]; then
      cp unpacked/lib/udev/rules.d/*.rules $out/etc/udev/rules.d/
    fi

    # $out/bin/LinkServer execs the opt/ tree; dfu-util is required by
    # the deb's Depends and used for MCU-Link probe firmware updates.
    makeWrapper $out/opt/LinkServer/LinkServer $out/bin/LinkServer \
      --prefix PATH : ${lib.makeBinPath [ dfu-util ]}

    runHook postInstall
  '';

  meta = {
    description = "NXP LinkServer utility for launching and managing GDB servers for NXP debug probes";
    homepage = "https://www.nxp.com/design/design-center/software/development-software/mcuxpresso-software-and-tools-/linkserver-for-microcontrollers:LINKERSERVER";
    license = lib.licenses.unfree;
    platforms = [ "x86_64-linux" ];
    mainProgram = "LinkServer";
  };
}
