# mysbx microvm-ch live-validation log

> **Scope / current status:** The 2026-11-07 nested run below
> covered boot/kernel/exit/console/plan probes; the 2026-11-08
> clean-host run (bd myconfig-4mya) added the baked-store, scratch,
> mux-session and egress acceptances; the 2026-12-27 KVM-builder run
> (bd myconfig-micl) added guest reboot and panic. Remaining unrecorded:
> scratch-stress, detach and nested-virt=on runs. See the canonical
> current
> [`backend-comparison.md`](./backend-comparison.md);
> backends.md D11 is the decision record.

The runbook (`../nix/microvm-ch-live-validation.sh`, the
microvm-qemu twin's scripted half of bd myconfig-9wkp.9) prints one
PASS/FAIL per probe. A FAIL invalidates the decision row.
backends.md D11 is the decision record.

## 2026-11-07, host: a microvm-qemu sandbox with nested-virt (x86_64, KVM accels=host), bd myconfig-9wkp.9

`MYSBX=<wrapped> ./nix/microvm-ch-live-validation.sh /tmp/ch-val-repo`
from the `mysbx/cloud-hyporvisor` branch checkout, wrapped mysbx
built from the tree (microvm-ch enabled, the SHARED rootfs and the
PVPANIC_PCI kernel):

- PASS 1 boot — one-shot `true` boots the pinned kernel through the
  bwrap → mysbx-microvm-ch → rootless virtiofsd ×N + passt +
  cloud-hypervisor chain; the shared PID-1 init runs the payload
  from the manifest's argv records; CH exits 0 after ~2.5 s
- PASS 2 guest kernel — `uname -r` inside the VM is 6.12.115, the
  PINNED kernel (`-linux-6.12.115/bzImage`), not the host's
- PASS 3 exit code — payload `sh -c "exit 7"` surfaces as 7
  (manifest argv + the 16550 serial channel, bd myconfig-9wkp.4)
- PASS 3b signal death — a SIGKILL'd payload surfaces as 137
- PASS 4 console — the verbose run carries the kernel log (the
  virtio console hvc0 rides `--console tty`; the log starts at the
  driver's bring-up, so the probe greps the timestamp shape)
- PASS 5 live-repo edit — a `touch` through the workspace bind
  reached the host repo tree
- PASS 6 ro rootfs — a write to / refused (virtiofsd `--readonly`)
- PASS 7 network shared — the passt NIC is up with the PINNED MAC
  (9a:55:9a:55:9a:55), the static SLiRP plan applied (10.0.2.15/24,
  gw 10.0.2.2)
- SKIP 7b egress — this host interface is 10.0.2.15/24 itself (the
  spike's nested-sandbox SNAT collision): passt's SNAT return
  traffic is delivered host-locally. A clean host runs the probe.
- PASS 9 dry-run surface — `--kernel`/`--exit-channel`/`--init`
  (`/bin/mysbx-init`)/`--manifest` present, NO `--krun-overlay`
- PASS 10 guest bootstrap — devpts, /dev/shm, /dev/fd, lo UP (the
  shared PID-1 bootstrap, backend-agnostic)
- PASS 11 nested=off — the default CPU carries NO vmx/svm (D27's
  inversion: CH defaults nested ON, the launcher forces OFF; the
  nested-virt=on half is the qemu runbook's live-accepted contract)

Live findings fixed during the run (each a commit on this branch):

1. the VM arms' bwrap view lacked `/etc/passwd`+`/etc/group` —
   passt drops to nobody at startup and died on the unnamed user db
   (the spike's own finding, now also a bind of the run pipeline)
2. cloud-hypervisor 54's `--disk` spelling is `image_type=`, not
   `format=` (the qemu twin's word) — both disk argv and goldens
   moved
3. the CH trust write into the staged `gittrust-*` slots was
   qemu-only — the govd rule now covers both VM backends
4. the teardown-timeout thread held the launcher's exit for the
   full timeout — a clean 2 s run never returned; the waiter now
   ends the moment the VM exits (a channel's recv_timeout)

## 2026-11-08, host thing (clean host, x86_64 Framework AMD), bd myconfig-4mya

A real working agent session (pi, herdr-muxed) on host thing's
production wrapper, `microvm-ch` enabled via
`hosts/host.thing/default.nix` (`myconfig.ai.dev.mysbx.microvm-ch.enable
= true`, alongside krun + microvm-qemu, `vm.store.enable`), running
inside a cloud-hypervisor microVM — the clean-host acceptance the
nested run could not deliver:

- PASS store=baked — `MYSBX_VM_STORE_DISK=1` pinned; the guest
  mounts the erofs store image as /dev/vdb at /nix (erofs ro), the
  store overlay's upper+work dirs live on the scratch
- PASS scratch — `MYSBX_VM_SCRATCH=1` pinned; /dev/vda (ext4, 100g)
  at /mysbx-nix, writable, carries the overlay upper
- PASS mux session — `MYSBX_MULTIPLEXER=herdr`; the session runs
  in a herdr pane, the server reachable via its socket
- PASS 7b egress (clean host) — DNS via the pinned resolver
  10.0.2.3, HTTPS 1.1.1.1:443 and github.com both 200, five for
  five TCP connects; no SNAT collision (thing's LAN is outside
  10.0.2.0/24)
- PASS host-loopback mapping — in-guest curl
  `http://10.0.2.2:4000/v1/models` returns thing's LiteLLM model
  list; the evaluated `microvm-ch.env` (OPENAI_BASE_URL et al.)
  matches the in-guest reality
- PASS full nix eval inside the guest — `nix eval --raw
  .#nixosConfigurations.test-thing.config.networking.hostName`
  through the baked store + scratch + passt egress: `thing` in
  1m51s, including fetching flake inputs over the network

The session doubles as the acceptance for bd myconfig-4mya
(closed); its duplicate myconfig-vhug closed with it.

## 2026-12-27, Nix build on a KVM builder (x86_64), bd myconfig-micl

Throwaway derivations with `requiredSystemFeatures = [ "kvm" ]`:
cloud-hypervisor 55.0.0, guest kernel 6.12.123, the shared rootfs.
"Old" is the launcher before `--guest-reset-action=exit-vmm` and
`reboot=t panic=-1`, "new" is the one with them.

The launcher driven directly, `--network none`:

| guest | exit channel | old | new |
| --- | --- | --- | --- |
| `true` / `exit 7` / SIGKILLed payload | yes | 0 / 7 / 137 | 0 / 7 / 137 |
| `true` / `exit 7` | no | 0 / 0 | 125 / 125 |
| `reboot -f` | yes | 125 after 61 s | 125 after 1 s |
| `reboot -f` | no | 1 after 61 s | 0 after 1 s |
| `poweroff -f` by the payload | yes / no | 125 / 0 | 125 / 0 |
| sysrq panic (1, 2 and 4 vCPUs) | yes | 125, killed by the launcher | 125, CH exits by itself |
| sysrq panic (1, 2 and 4 vCPUs) | no | 0 | 125, CH exits by itself |
| sysrq panic with `kernel.panic=0` | yes / no | 125 / 0 | 125 / 125, killed after 2 s |
| panic after the exit line (`mysbx-exit:5`) | yes | 5 | 5 |

- The payload started once in every row, also in the old one. A guest
  reboot did not re-run it: CH reset the VM, waited 60 s for the
  virtiofsd sockets ("Timed out waiting for vhost-user connection")
  and failed.
- Ten more panics with the new launcher: 125 each time, and CH was gone
  35 to 45 ms after the pvpanic event. The slowest other panic that
  ended CH by itself took 196 ms.
- Without the exit channel the payload is PID 1, so its normal exit
  panics the guest and now fails the run. A reboot looks like a poweroff
  and returns 0. `mysbx` always passes `--exit-channel`.

The runbook through `mysbx run` (nested bwrap), once without a terminal
and once on a pseudo-terminal: probes 1 to 6, 7, 9 to 11 and the new
probes 12 (guest reboot) and 13 (guest panic) PASS with the new launcher.
With the old launcher probe 12 fails after its 45 s limit, which ends the
script.

Not run: 7b egress (no internet in the build sandbox; the probe was
patched out), an interactive session, and any run on a mysbx host.
