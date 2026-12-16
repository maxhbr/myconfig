# Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
final: prev: {
  # Point-to-point address fix: without it `runsc start` aborts with
  # EADDRNOTAVAIL on any host whose sandbox netns carries a tun-style address
  # (`10.0.0.2 peer 10.0.0.1/32`) — which is every host running OpenVPN or
  # WireGuard, because pasta names its tap after the host's default-route
  # interface and copies that interface's addresses into the sandbox netns.
  # Patching is what lets the sandboxes keep runsc's default `--network=sandbox`,
  # i.e. gVisor's own userspace netstack. The alternative workaround,
  # `--network=host`, would make the untrusted workload's sockets go straight to
  # the host kernel's TCP/IP stack — a large attack surface that gVisor exists to
  # remove. See ../docs/debug-runsc-tun0-netns.md.
  gvisor = prev.gvisor.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./patches/gvisor-remove-p2p-addresses.patch ];
  });
}
