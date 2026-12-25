# Copyright 2016-2025 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
{
  config,
  pkgs,
  lib,
  myconfig,
  inputs,
  ...
}:
{
  imports = [
    ./hardware-configuration.nix
    ../../hardware/efi.nix
    ../../hardware/btrfs.nix
    inputs.nixos-hardware.nixosModules.framework-desktop-amd-ai-max-300-series
    {
      myconfig.observability = {
        host_hostname = "nuc";
        client = {
          enable = true;
        };
      };
    }
    (myconfig.metadatalib.fixIp "enp191s0")
    (myconfig.metadatalib.setupAsBuildMachine [
      myconfig.metadatalib.get.hosts.p14.pubkeys."id_ed25519_no_pw.pub"
    ])
    (myconfig.metadatalib.substituterHostFor "f13")
    { environment.systemPackages = with pkgs; [ linuxPackages.usbip ]; }
    {
      # programs.mosh.enable = lib.mkDefault true;
      services.eternal-terminal = {
        enable = true;
        port = 22022;
      };
      networking.firewall.allowedTCPPorts = [ 22022 ];
      networking.firewall.allowedUDPPorts = [ 22022 ];
    }
    ./myconfig.agentUsers.nix
    ../shared.deployedServices.nix
    ./services.caddy.nix
    ./services.forgejo.nix
    ./services.gitolite.nix
    (
      { ... }:
      {
        myconfig.ai.llmops.localModels = [
          {
            port = 22546;
          }
          {
            port = 22545;
          }
        ];
      }
    )
    ./nixpkgs.overlays.llama-cpp-kolibri.nix
    ./nixpkgs.overlays.llama-cpp-glimmer.nix
    ./myconfig.ai.llmops.llama-cpp
    ./myconfig.observability.llama-swap-metrics.nix
    ./myconfig.ai.vllm
    ./myconfig.ai.ninfer
    ./myconfig.ai.sglang
    ./services.open-webui.nix
    # ./services.qdrant.nix
    ./services.litellm.nix
    ./services.orca.nix
    ./specialisation.nix
    ./hardware.Radeon8060S.nix
    ./hardware.RTX5090.nix
    ./disk.nix
    ./btr2-pool.nix
    {
      home-manager.sharedModules = [
        {
          services.swayidle.enable = lib.mkForce false;
          services.wayvnc.enable = true;
        }
      ];
    }
    {
      security.pam.loginLimits = [
        {
          domain = "@wheel";
          item = "memlock";
          type = "soft";
          value = "unlimited";
        }
        {
          domain = "@wheel";
          item = "memlock";
          type = "hard";
          value = "unlimited";
        }
      ];
    }
  ];

  config = {
    networking.hostName = "thing";
    networking.hostId = "3e7c8a1f";
    networking.useDHCP = false;
    system.nixos.tags = config.myconfig.hardware.gpu.variant;

    nix.gc.dates = "daily";
    myconfig.nix.gc = {
      minFree = 20 * 1024 * 1024 * 1024;
      maxFree = 60 * 1024 * 1024 * 1024;
    };

    myconfig = {
      persistence.impermanence = {
        enable = true;
        soft_permanence_for_boot = false;
        tmpfs_size = "20%";
        btrfs_device = "/dev/mapper/enc-pv";
      };
      headless.enable = true;
      # Reachable over the LAN (ssh/22 is open on every interface), so
      # ban brute-force attempts and keep the evidence.
      networking.hardening.enable = true;
      security.audit.enable = true;
      desktop = {
        enable = true;
        wayland = {
          enable = true;
          selectedSessions = [
            "niri"
            # "labwc"
          ];
          directLoginFirstSession = true;
        };
        # imagework.enable = true; # https://github.com/NixOS/nixpkgs/issues/425306
        # imagework.myphoto.enable = true;
      };
      ai = {
        llmops = {
          enable = true;

          pull_models = {
            enable = true;
          };
          inference-cpp = {
            enable = true;
          };
          comfyui = {
            enable = true;
          };
          container = {
            crawl4ai = {
              enable = false;
            };
            headroom = {
              enable = false;
              targetApiUrl = "http://litellm.thing.wg0.maxhbr.local/v1";
            };
          };
        };

        dev.enable = true;
        # Model defaults for every agent harness (hermes, pi, opencode,
        # aichat), routed through this host's own LiteLLM (the providers
        # `gfx1151:`/`rtx5090:` are thing's GPU backends):
        #   - huge: Muse-Glimmer-1.5-30B INT4 (llama.cpp, DFlash) on
        #     the gfx1151 llama-swap. The `rtx5090:` twin of the same
        #     INT4 weights only joins the 33656 router under the
        #     `glimmer` specialisation, so the `gfx1151:` ID is the one
        #     served in the parent config. Reasoning is mandatory on
        #     this model (default xhigh), so it must not replace the
        #     fast default below.
        #   - fast: Qwen3.6-35B-A3B-UD-Q5_K_XL on the rtx5090 router
        dev.defaultHugeModel = "gfx1151:Muse-Glimmer-1.5-30B-INT4";
        dev.defaultFastModel = "rtx5090:Qwen3.6-35B-A3B-UD-Q5_K_XL";
        dev.mysbx.enable = true;
        dev.mysbx = {
          config = {
            memory = lib.mkDefault "8g";
            cpus = lib.mkDefault 8;
          };
          podman.enable = true;
          krun.enable = true;
          # Sparse: only the guest's writes fill it. Sized for
          # in-sandbox kernel builds.
          krun.nix.scratchSize = "100g";
          vm.store.enable = true;
          microvm-qemu.enable = true;
          microvm-ch.enable = true;
        };
        dev.lmstudio = {
          enable = true;
        };
        dev.hermes = {
          enable = true;
          service = {
            enable = true;
            microvm = {
              enable = true;
              autostart = true;
            };
          };
        };
        # open-webui = {
        #   enable = true;
        # };
      };
      containers.n8n.enable = false;
      dev = {
        core.enable = true;
        difftastic.enable = true;
        rust.enable = true;
        # The embedded toolchain for host and `mysbx-embedded` sandbox
        # (modules/dev/dev.embedded.nix) — thing is the firmware workstation.
        embedded.enable = true;
      };
      virtualisation.enable = true;
    };

    virtualisation = {
      podman.enable = true;
      oci-containers = {
        backend = "podman";
      };
      libvirtd.enable = true;
    };

    services.hardware.bolt.enable = true;

    hardware.enableRedistributableFirmware = true;

    boot = {
      loader = {
        systemd-boot.enable = true;
        efi.canTouchEfiVariables = true;
      };
      initrd = {
        supportedFilesystems = [
          "btrfs"
          "luks"
          "nfs"
        ];
        kernelModules = [ "nfs" ];
      };
    };

    # This value determines the NixOS release from which the default
    # settings for stateful data, like file locations and database versions
    # on your system were taken. It‘s perfectly fine and recommended to leave
    # this value at the release version of the first install of this system.
    # Before changing this value read the documentation for this option
    # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html).
    system.stateVersion = lib.mkForce "25.05"; # Did you read the comment?
  };
}
