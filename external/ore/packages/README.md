# ORE Engine Binary Packages

Self-contained `ore` engine packages consumed by `ores.compute` --
`ores.compute.wrapper` downloads and extracts one of these tarballs per
node, then spawns the packaged executable directly against a job's
`Input/` directory. See `projects/ores.compute/wrapper/src/app/application.cpp`.

## Quick Start

The packages are built and released by the Engine fork's
`.github/workflows/package-ore.yml`
(https://github.com/OreStudio/Engine), one release per engine version.

```bash
gh release download ore-packages-1.8.18.0 -R OreStudio/Engine -D <new-empty-dir>
cd <new-empty-dir> && sha256sum -c SHA256SUMS
```

`methodology.txt` gives the full procedure: review, vendor, seed,
publish and commit.

## Data Files

| File | Description |
|------|--------------|
| `ore-<version>-<platform>.tar.gz` | Self-contained engine package for `x64-linux`, `x64-osx` or `x64-windows`: the engine executable, the libraries it needs, licences and the minimal `manifest.json` `ores.compute.wrapper` reads. |
| `ore-<version>-<platform>.provenance.json` | Build configuration, exact Engine revision, runtime file hashes and the archive's SHA-256. |
| `ore-<version>-<platform>.diff-report.txt` | Sign-off report from the package's self-test: tolerant CSV diff against `TA002_IR_Swap`'s `ExpectedOutput`, flagging any new or removed columns for review. |
| `ore-<version>.release-note.txt` | The release note of one engine version, published with each of its packages. |
| `TA002_IR_Swap.tar.gz` | A sample job input (20Y EUR fixed-vs-float IR swap, from `external/ore/examples/Academy/TA002_IR_Swap/Input/`) used to smoke test the compute grid. Not an engine package itself. |
| `manifest.json` | Provenance for every package in this directory: engine commit and date, build, checksums, and what superseded what (and why). |

## Runtime contract

Every package's runtime manifest keeps the wrapper's contract, for
example on Windows:

```json
{"executable": "ore.exe", "args": ["Input/ore.xml"]}
```

Platform identity belongs in the package filename, provenance, and compute
app-version/platform registration, not a runtime manifest field.

The Windows worker must preserve native environment entries, including
empty values, when starting the engine while setting `TZ=UTC`. Older wrappers
that convert each environment value to UTF-8 can fail before engine launch
with `size_as_utf8: The parameter is incorrect`; the native environment
handoff in `ores.compute.wrapper` fixes this.

Packages before 1.8.18.0 were built with scripts in this repository,
under `external/ore/tools/`, which their provenance files name. Commit
`7ee31db9ba` is the last that holds them. The scripts now live in the
Engine fork under `Tools/Packaging/`.

## Regenerating

Never hand-edit a package tarball or its manifest.json. To take up a new
engine version, download its release and follow `methodology.txt`.

## Data Source

ORE Engine, OreStudio's fork of OpenSourceRisk/Engine:
https://github.com/OreStudio/Engine (fork) /
https://github.com/OpenSourceRisk/Engine (upstream).

## Related Files

- Packaging workflow: `.github/workflows/package-ore.yml` in https://github.com/OreStudio/Engine
- Tolerant CSV comparator: `external/ore/tools/compare_csv.py`
- Methodology: `external/ore/packages/methodology.txt`
- Consuming component: `projects/ores.compute/wrapper/src/app/application.cpp`
- Compute app seed (engine_version/package_uri): `projects/ores.sql/populate/compute/compute_ore_app_seed.sql`
