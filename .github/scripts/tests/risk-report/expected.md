<!-- dotfiles-ci:risk-report -->
## What might break

**Risk: HIGH** · base `abc1234` → head `def5678` · [workflow run](https://github.com/Gako358/dotfiles/actions/runs/123456789)

### Findings
| Level | Host | Finding |
|---|---|---|
| HIGH | - | `build-package` failure |
| HIGH | aanallein | NixOS release 27.05 → 27.11 |
| HIGH | rhuidean | No result (job failed or was cancelled) |
| HIGH | terangreal | Critical package `hyprland` 0.56.1 → 0.57.0+date=2026-12-19_4e734b4 (major) |
| HIGH | terangreal | Critical package `linux` 6.18.68 → 6.19.2 (major) |
| HIGH | terangreal | Critical package `systemd` 262.2 → 263.0 (major) |
| HIGH | tuathaan | Head build failed |
| MEDIUM | - | Input `new-input` added |
| MEDIUM | terangreal | 1 new evaluation warning(s) |
| MEDIUM | terangreal | Closure size changed +12.0% |
| MEDIUM | terangreal | Explicit package `old-pkg` removed |
| LOW | - | Input `unpinned-stale` last updated 2571 days ago |

### Hosts
| Host | Mode | Base | Head | NixOS | Kernel | Closure | Packages |
|---|---|---|---|---|---|---|---|
| aanallein | eval | ok | ok | 27.05 → 27.11 | 6.18.68 → 6.18.68 | - | - |
| rhuidean | eval | - | - | - | - | - | - |
| terangreal | build | ok | ok | 27.05 → 27.05 | 6.18.68 → 6.19.2 | 9.31 GiB → 10.43 GiB (+12.0%) | 3 U · 1 R |
| tuathaan | build | ok | failed | 27.05 → 27.05 | 6.18.68 → 6.18.68 | - | - |

### Flake inputs
| Input | Change | From | To | Compare |
|---|---|---|---|---|
| new-input | added |  | `newinpu` (2027-01-03) | - |
| nixpkgs | updated | `0000000` (2023-11-14) | `0000000` (2027-01-09) | https://github.com/nixos/nixpkgs/compare/0000000000000000000000000000000000old1...0000000000000000000000000000000000new1 |

### CI jobs
| Job | Result |
|---|---|
| matrix | success |
| build-host | success |
| eval-host | success |
| flake-check | success |
| build-package | failure |

### Errors

<details>
<summary>Errors</summary>

**tuathaan** (head)

```
error: builder for '/nix/store/xxxx-tuathaan-system.drv' failed with exit code 1
       last 10 log lines:
       > building tuathaan configuration
       > compiling systemd-boot entries
       > error: assertion failed: hardware.cpu.amd.updateMicrocode
```

</details>

### New evaluation warnings

<details>
<summary>New evaluation warnings</summary>

**terangreal**

```
new warning B
```

</details>

### Package changes

<details>
<summary>terangreal: 3 upgraded, 0 added, 1 removed</summary>

```
[U ] #1  linux         6.18.68 -> 6.19.2
[U ] #2  systemd       262.2 -> 263.0
[U ] #3  hyprland      0.56.1 -> 0.57.0+date=2026-12-19_4e734b4
[R*] #4  old-pkg       1.2.3 ->
Closure size: 10000000000 -> 11200000000 (+1200000000)
```

</details>
