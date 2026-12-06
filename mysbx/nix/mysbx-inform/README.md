# The `/mysbx-inform` skill fragments

The shared source material of the `/mysbx-inform` skill (bd
myconfig-a2nj): a per-run briefing rendered into a skill so an
in-sandbox agent never has to look up the `MYSBX_*` environment
itself. The mysbx flake exposes these files as
`lib.mysbxInformFragments`; the myconfig agent-harness integrations
consume them:

- `template.md` — the briefing skeleton with `{{placeholder}}` slots
- `backends.json` — the "what this backend means" prose, mirroring
  `mysbx-rs/src/backends.rs` REGISTRY and `docs/design/config.md`
  D20/D21/D27, `docs/design/backends.md`
- `networks.json` — the network policy prose, mirroring D20

Renderers (one per harness, since each harness needs its own
per-run write path):

- pi: a generated extension (`myconfig.ai.dev.pi-coding-agent`'s
  `mysbx-inform-extension.ts`) writes the rendered skill at
  `resources_discover`
- freehand: the sandbox shim runs `mysbx-inform-render.jq` and
  merges the result into the per-run skills view

Both substitute the placeholders from the `MYSBX_*` identity
variables (`docs/design/config.md` D14); unknown keys render empty.
Update the prose here when a backend or network profile changes —
both harnesses pick it up.
