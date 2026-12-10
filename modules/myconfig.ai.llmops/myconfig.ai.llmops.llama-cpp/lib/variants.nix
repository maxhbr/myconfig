# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Model "variant" expansion: a single declarative model entry with
# `variants = { foo = { ... }; }` is expanded into multiple flat model
# entries (`<name>` plus `<name>-<variantName>`).
#
# `meta_variants = [ [ cell... ] [ cell... ] ]` declares orthogonal
# DIMENSIONS of variants: the alternatives within one inner list are
# mutually exclusive, every inner list is combined with every other,
# and each dimension carries an implicit "skip" option. `expandMetaVariants`
# lowers such a declaration into plain `variants` before any consumer
# sees the model, so consumers only ever deal with the flat form.
{ lib }:
let
  # Each unpacked model entry carries three computed fields that
  # downstream publishers (router.nix, llama-swap.nix) propagate into
  # `myconfig.ai.llmops.localModels` so consumers can distinguish (and trace
  # the lineage of) the entries they see:
  #
  #   _kind     -> "base" / "variant" — classification of the unpacked
  #                entry. A third localModels kind ("alias") is
  #                emitted later by the publishers, because aliases
  #                never have their own llama-cpp model entry, they
  #                are just additional names attached to a parent
  #                base/variant model.
  #
  #   _baseName -> the *name of the base model this entry derives
  #                from*. For a "base" entry that's its own name; for
  #                a "variant" entry that's `model.name` (the
  #                pre-variant-suffix name). Publishers use this to
  #                build the lineage portion of the `tags` list:
  #                  - base    -> lineage = []
  #                  - variant -> lineage = [ _baseName ]
  #                  - alias of base    -> lineage = [ <base.name> ]
  #                  - alias of variant -> lineage = [ <variant.name>,
  #                                                    <base.name> ]
  #
  #   _userTags -> the user-provided `tags` from the model declaration
  #                (and, for a variant, with the variant's own `tags`
  #                appended). Publishers merge this list after the
  #                lineage tags and dedupe to form the final published
  #                `tags`. Aliases inherit the full `_userTags` of
  #                their parent model entry verbatim — so a tag set on
  #                a base flows into the base entry itself, all of its
  #                variants, and every alias attached to either.
  #
  #   _capabilities -> the user-declared `capabilities` of the model
  #                (and, for a variant, the parent's merged with the
  #                variant's own, deduped). Same inheritance as
  #                `_userTags`. Unlike `tags`, these are structured
  #                facts about the model ("thinking", "tools",
  #                "vision", "agentic"), NOT emitted into
  #                llama-server's INI `tags=`; they are published as
  #                localModels tags (prefixed "cap:") so LiteLLM and
  #                the agents can filter on them, and rendered in
  #                models.md.
  #
  # `reasoning` is a plain (user-facing) field: a variant inherits the
  # parent's value unless its own `reasoning` is set — `false` drops it,
  # an attrset replaces it (see options.nix).
  #
  # Write `params` (not `args`): every consumer (scripts.nix,
  # llama-swap.nix, router.nix) reads `model.params`. The earlier
  # `args = ...` was a typo that silently dropped per-variant `params`
  # and `mmproj` overrides while letting `ctxSize` / `aliases` through.
  # Variants can also override `cacheType`, `parallel` and `kvUnified`.
  applyVariant =
    variantName: variant: model:
    (builtins.removeAttrs model [ "variants" ])
    // {
      name = "${model.name}-${variantName}";
      _kind = "variant";
      _baseName = model.name;
      _userTags = (model.tags or [ ]) ++ (variant.tags or [ ]);
      _capabilities = lib.unique ((model.capabilities or [ ]) ++ (variant.capabilities or [ ]));
      inherit (variant) aliases;
      reasoning =
        let
          v = variant.reasoning or null;
        in
        if v == null then
          model.reasoning or null
        else if v == false then
          null
        else
          v;
      params =
        model.params
        ++ variant.params
        ++ (lib.optionals (variant.mmproj != null) [
          "--mmproj"
          variant.mmproj
        ]);
    }
    // lib.optionalAttrs (variant.ctxSize != null) { inherit (variant) ctxSize; }
    // lib.optionalAttrs (variant.cacheType != null) { inherit (variant) cacheType; }
    // lib.optionalAttrs (variant.parallel != null) { inherit (variant) parallel; }
    // lib.optionalAttrs (variant.kvUnified != null) { inherit (variant) kvUnified; };

  unpackContainedVariants =
    model:
    [
      (
        (builtins.removeAttrs model [ "variants" ])
        // {
          _kind = "base";
          _baseName = model.name;
          _userTags = model.tags or [ ];
          _capabilities = model.capabilities or [ ];
        }
      )
    ]
    ++ map (
      variantName:
      let
        variant = lib.getAttr variantName model.variants;
      in
      applyVariant variantName variant model
    ) (builtins.attrNames model.variants);

  # --- meta_variants -------------------------------------------------------

  # The per-cell fields that CONCATENATE when cells combine (dimension
  # order, first dimension first), versus the nullable fields where the
  # LAST non-null value wins (later dimensions override earlier
  # ones). `name` is the suffix token, never a merged field.
  concatCellFields = [
    "params"
    "aliases"
    "capabilities"
    "tags"
  ];
  lastNonNullCellFields = [
    "ctxSize"
    "cacheType"
    "parallel"
    "kvUnified"
    "mmproj"
    "reasoning"
  ];

  # Merge the chosen cells of ONE combination into a plain variant
  # value. `cells` is the list of non-skipped cells in dimension
  # order.
  mergeCells =
    cells:
    let
      concatField = f: lib.concatLists (map (c: c.${f} or [ ]) cells);
      lastNonNull =
        f:
        let
          nonNull = lib.filter (v: v != null) (map (c: c.${f} or null) cells);
        in
        if nonNull == [ ] then null else lib.last nonNull;
    in
    builtins.foldl' (acc: f: acc // { ${f} = concatField f; }) { } concatCellFields
    // builtins.foldl' (acc: f: acc // { ${f} = lastNonNull f; }) { } lastNonNullCellFields;

  # The plain `variants` attrset a `meta_variants` declaration lowers
  # to.
  #
  # Combination order: by DESCENDING number of chosen dimensions
  # (fullest combinations first), and within equal length in
  # dimension-major, alternative-minor declaration order. The
  # all-skip combination is the base model itself and is not
  # emitted.
  #
  # For [[a, b, c], [d]] this generates, in order:
  #   a-d, b-d, c-d, a, b, c, d
  expandMetaVariants =
    metaVariants:
    let
      dims = metaVariants;
      nDims = builtins.length dims;

      # Enumerate all choice patterns: one list per combination, each
      # entry either null ("skip this dimension") or the chosen cell.
      # Built by forward recursion over the dimensions, so patterns
      # come out in dimension-major, alternative-minor order.
      patterns =
        let
          step =
            acc: dimIdx:
            let
              cells = builtins.elemAt dims dimIdx;
              options = [ null ] ++ cells;
            in
            lib.concatMap (prefix: map (cell: prefix ++ [ cell ]) options) acc;
        in
        builtins.foldl' step [ [ ] ] (lib.genList (i: i) nDims);

      # Keep every pattern except all-skip; drop the nulls.
      chosen = builtins.filter (p: p != [ ]) (map (p: lib.filter (c: c != null) p) patterns);

      # Sort by descending length, stable within equal length.
      # builtins.sort is not stable, so decorate with the generation
      # sequence number first.
      decorated = lib.imap1 (seq: value: { inherit seq value; }) chosen;
      sorted = builtins.sort (
        a: b:
        if builtins.length a.value != builtins.length b.value then
          builtins.length a.value > builtins.length b.value
        else
          a.seq < b.seq
      ) decorated;

      fromPattern =
        p:
        let
          cells = p.value;
        in
        {
          name = lib.concatStringsSep "-" (map (c: c.name) cells);
          value = mergeCells cells;
        };

      expanded = map fromPattern sorted;

      # Duplicate detection: attrset construction below silently keeps
      # the LAST entry for a duplicate name, so check explicitly.
      names = map (e: e.name) expanded;
      duplicateName =
        let
          go =
            {
              seen ? [ ],
              dup ? null,
            }:
            n:
            if dup != null then
              { inherit seen dup; }
            else if lib.elem n seen then
              {
                inherit seen;
                dup = n;
              }
            else
              {
                seen = seen ++ [ n ];
                inherit dup;
              };
        in
        (lib.foldl' go { } names).dup;
    in
    if metaVariants == [ ] then
      { }
    else if duplicateName != null then
      builtins.throw "meta_variants: generated variant name '${duplicateName}' appears more than once — make the cells' name tokens unique across combinations"
    else
      builtins.foldl' (acc: e: acc // { ${e.name} = e.value; }) { } expanded;

  # Expand `meta_variants` on a model into its `variants` attrset,
  # BEFORE the model is consumed by `unpackModels` or by any direct
  # `model.variants` reader (e.g. the alias gatherer in the host
  # default.nix). Generated entries collide-check against the model's
  # explicit `variants` keys.
  withExpandedMetaVariants =
    model:
    if (model.meta_variants or [ ]) == [ ] then
      model
    else
      let
        generated = expandMetaVariants model.meta_variants;
        explicit = model.variants or { };
        collisions = lib.filter (n: builtins.hasAttr n explicit) (builtins.attrNames generated);
      in
      if collisions != [ ] then
        builtins.throw "model '${model.name}': meta_variants generated variant(s) '${lib.concatStringsSep ", " collisions}' colliding with explicit variants of the same name"
      else
        (builtins.removeAttrs model [ "meta_variants" ])
        // {
          variants = explicit // generated;
        };
in
{
  inherit applyVariant unpackContainedVariants;
  inherit expandMetaVariants withExpandedMetaVariants;

  # Convenience: expand a list of model definitions into the flat list of
  # post-variant model entries used everywhere else in the module.
  unpackModels =
    models: lib.concatMap (m: unpackContainedVariants (withExpandedMetaVariants m)) models;
}
