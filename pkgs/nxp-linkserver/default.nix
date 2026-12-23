# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# NXP LinkServer — the MCUXpresso debug host daemon: launches GDB
# servers for NXP probes (MCU-Link, LPC-Link2, OpenSDA) and their
# CMSIS-DAP cores, plus `bootloader` and `winusb` subcommands. NXP
# ships it only as a login-gated makeself .deb.bin download, hence
# `requireFile`. See doc/TODOs/fill-nxp-linkserver-requirefile-hash.md
# for how to obtain the file and fill in the real sha256.
{
  lib,
  stdenv,
  requireFile,
  dpkg,
  autoPatchelfHook,
  makeWrapper,
  libusb1,
  udev,
  zlib,
  ncurses5,
  pcsclite,
  dfu-util,
}:
stdenv.mkDerivation rec {
  pname = "nxp-linkserver";
  version = "25.12.83";

  src = requireFile {
    name = "LinkServer_${version}.x86_64.deb.bin";
    # Placeholder: replace with the hash of the manually downloaded file
    # (see the TODO doc referenced at the top of this file).
    sha256 = lib.fakeSha256;
    url = "https://www.nxp.com/design/design-center/software/development-software/mcuxpresso-software-and-tools-/linkserver-for-microcontrollers:LINKERSERVER";
  };

  nativeBuildInputs = [
    dpkg
    autoPatchelfHook
    makeWrapper
  ];

  buildInputs = [
    stdenv.cc.cc.lib
    libusb1
    udev
    zlib
    ncurses5
    pcsclite
  ];

  unpackPhase = ''
    runHook preUnpack
    # The .deb.bin is a makeself archive; extract without executing it.
    sh "$src" --noexec --target ./extracted
    dpkg-deb -x ./extracted/LinkServer_*.deb ./unpacked
    runHook postUnpack
  '';

  installPhase = ''
    runHook preInstall

    mkdir -p $out/opt/LinkServer
    mkdir -p $out/bin
    mkdir -p $out/etc/udev/rules.d

    cp -r unpacked/usr/local/LinkServer/* $out/opt/LinkServer/

    # Bundled udev rules for MCU-Link / LPC-Link2 / OpenSDA
    if [ -d "unpacked/lib/udev/rules.d" ]; then
      cp unpacked/lib/udev/rules.d/*.rules $out/etc/udev/rules.d/
    elif [ -d "unpacked/etc/udev/rules.d" ]; then
      cp unpacked/etc/udev/rules.d/*.rules $out/etc/udev/rules.d/
    fi

    # LinkServer execs dfu-util and loads libusb/udev relative to itself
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
