# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# FreeHand (https://github.com/microsoft/FreeHand) — Microsoft's agent
# harness that "leaves the decisions to the model": a ~200-word prompt,
# one bash tool, a context the model edits itself. Pure Python (3.10+),
# published as `freehand-ai` on PyPI; the command, the import package
# and the harness are all called `freehand`.
#
# NOT to be confused with pkgs.libfreehand (the Adobe FreeHand import
# library). Not yet in nixpkgs by-name, so packaged here.
#
# Built from the upstream source rev (the same tree the desktop app
# builds from), not the PyPI wheel: the package-data the runtime reads
# at import time (prompt.md, model-metadata.json, model-icons.json,
# runtime/*.sh, web/*) is declared for setuptools' package finder and
# the sdist ships it, but fetching by the PEP 503-normalized pname
# (`freehand-ai`) misses because the sdist FILENAME keeps upstream's
# underscore spelling (`freehand_ai-…`). `fetchFromGitHub` pins the
# exact rev instead of relying on either filename convention.
#
# Runtime deps are exactly pyproject.toml's: prompt_toolkit, rich,
# anthropic (the OpenAI providers are stdlib urllib — the runtime is
# stdlib-only by design; `anthropic` is imported only when that
# provider is used).
#
# The anthropic SDK pin: upstream requires `anthropic>=1.13,<2` (SDK
# 2.x changes API-key authentication; compatible endpoints still
# require x-api-key), while nixpkgs carries 2.x. The 1.x pin below is
# the same version pin the `anthropic` nixpkgs package uses, with the
# version and hash swapped to the latest 1.x (1.17.0) — its own
# dependency list is unchanged against 2.x, so the override is a pure
# version downgrade. Drop it once upstream accepts SDK 2.x.
{
  lib,
  python3Packages,
  fetchFromGitHub,
}:

let
  anthropic-1x = python3Packages.anthropic.overridePythonAttrs (old: rec {
    version = "1.17.0";
    src = fetchFromGitHub {
      owner = "anthropics";
      repo = "anthropic-sdk-python";
      tag = "v${version}";
      hash = "sha256-A4MOxZKCsc9LFiVDH1pL6ejDchOopJ4jHQiZQAwfbVU=";
    };
  });
in
python3Packages.buildPythonApplication rec {
  pname = "freehand-ai";
  version = "0.1.2";
  pyproject = true;

  src = fetchFromGitHub {
    owner = "microsoft";
    repo = "FreeHand";
    rev = "v${version}";
    hash = "sha256-BxcvLk2qGXoet5gYE9Y9bIMOoUaU83xaHAmJEfzDD/o=";
  };

  build-system = [ python3Packages.setuptools ];

  dependencies =
    with python3Packages;
    [
      prompt-toolkit
      rich
    ]
    ++ [ anthropic-1x ];

  # the release tarball carries tests/, but they expect a networked
  # environment and models.dev; upstream CI gates them, we do not
  doCheck = false;

  pythonImportsCheck = [ "freehand" ];

  meta = {
    description = "Microsoft FreeHand agent harness that leaves the decisions to the model";
    longDescription = ''
      An agent harness that leaves the decisions to the model. Freehand
      gives a frontier model a runtime description of about 200 words,
      one bash tool, and control over its own context.
    '';
    homepage = "https://github.com/microsoft/FreeHand";
    changelog = "https://github.com/microsoft/FreeHand/blob/main/CHANGELOG.md";
    license = lib.licenses.mit;
    mainProgram = "freehand";
    platforms = lib.platforms.unix;
    maintainers = [ ];
  };
}
