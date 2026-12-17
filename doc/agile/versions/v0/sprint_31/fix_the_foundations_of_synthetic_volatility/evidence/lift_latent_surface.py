"""Lift the asset-class-free parts of the FX latent surface to latent_surface names.

Run from the repository root. Idempotent only on a clean tree: it asserts each cut point.
"""
import pathlib
import re
import subprocess

Q = pathlib.Path("projects/ores.analytics/quant")
INC = Q / "include/ores.analytics.quant"
SRC = Q / "src"


def git_mv(a, b):
    subprocess.run(["git", "mv", str(a), str(b)], check=True)


def licence(text):
    end = text.index(" */\n") + len(" */\n")
    return text[:end]


# 1. Split the FX quote layer out of the generator header and source.
gh = INC / "service/fx_vol_surface_generator.hpp"
gc = SRC / "service/fx_vol_surface_generator.cpp"
h = gh.read_text()
c = gc.read_text()
lic = licence(h)

start_marker = "/// Where one expiry of a surface is quoted: its market and the pair's convention.\n"
end_marker = "                          std::span<const double> deltas);\n"
s = h.index(start_marker)
e = h.index(end_marker, s) + len(end_marker)
fx_block = h[s:e]
h = h[:s] + h[e:].lstrip("\n")
h = h.replace('#include "ores.analytics.quant/math/fx_delta.hpp"\n', "")
h = h.replace('#include "ores.analytics.quant/math/fx_smile_quotes.hpp"\n', "")

fx_h = (lic +
        "#ifndef ORES_ANALYTICS_QUANT_SERVICE_FX_VOL_SURFACE_QUOTES_HPP\n"
        "#define ORES_ANALYTICS_QUANT_SERVICE_FX_VOL_SURFACE_QUOTES_HPP\n\n"
        '#include "ores.analytics.quant/export.hpp"\n'
        '#include "ores.analytics.quant/math/fx_delta.hpp"\n'
        '#include "ores.analytics.quant/math/fx_smile_quotes.hpp"\n'
        '#include "ores.analytics.quant/service/ssvi_calibration_engine.hpp"\n'
        "#include <expected>\n#include <span>\n#include <string>\n#include <vector>\n\n"
        "namespace ores::analytics::quant::service {\n\n" + fx_block +
        "\n}\n\n#endif\n")
(INC / "service/fx_vol_surface_quotes.hpp").write_text(fx_h)

cs = c.index("std::expected<std::vector<fx_vol_slice_quotes>, std::string>\nfx_vol_surface_quotes(")
ce = c.index("\n}\n", cs) + len("\n}\n")
fx_src = c[cs:ce]
c = c[:cs] + c[ce:].lstrip("\n")
fx_c = (lic +
        '#include "ores.analytics.quant/service/fx_vol_surface_quotes.hpp"\n'
        "#include <algorithm>\n#include <cmath>\n#include <format>\n\n"
        "namespace ores::analytics::quant::service {\n\n" + fx_src + "\n}\n")
(SRC / "service/fx_vol_surface_quotes.cpp").write_text(fx_c)

gh.write_text(h)
gc.write_text(c)
git_mv(gh, INC / "service/latent_surface_generator.hpp")
git_mv(gc, SRC / "service/latent_surface_generator.cpp")
git_mv(INC / "domain/fx_vol_surface_block.hpp", INC / "domain/latent_surface_block.hpp")
git_mv(SRC / "domain/fx_vol_surface_block.cpp", SRC / "domain/latent_surface_block.cpp")
git_mv(Q / "tests/fx_vol_surface_generator_tests.cpp", Q / "tests/latent_surface_generator_tests.cpp")
git_mv(Q / "tests/fx_vol_surface_block_tests.cpp", Q / "tests/latent_surface_block_tests.cpp")

# 2. Rename the identifiers and the include paths across the C++ tree.
RENAMES = [
    ("ORES_ANALYTICS_QUANT_SERVICE_FX_VOL_SURFACE_GENERATOR_HPP",
     "ORES_ANALYTICS_QUANT_SERVICE_LATENT_SURFACE_GENERATOR_HPP"),
    ("ORES_ANALYTICS_QUANT_DOMAIN_FX_VOL_SURFACE_BLOCK_HPP",
     "ORES_ANALYTICS_QUANT_DOMAIN_LATENT_SURFACE_BLOCK_HPP"),
    ("service/fx_vol_surface_generator.hpp", "service/latent_surface_generator.hpp"),
    ("domain/fx_vol_surface_block.hpp", "domain/latent_surface_block.hpp"),
    ("fx_vol_surface_generator", "latent_surface_generator"),
    ("fx_vol_surface_dynamics", "latent_surface_dynamics"),
    ("fx_vol_noise_profile_error", "contributor_noise_profile_error"),
    ("fx_vol_noise_profile", "contributor_noise_profile"),
    ("fx_vol_observation", "contributor_observation"),
    ("observe_fx_vol_point", "observe_contributor_point"),
    ("fx_vol_surface_block", "latent_surface_block"),
    ("fx_vol_surface_driver_id", "latent_surface_driver_id"),
    ("fx_vol_surface_driver_count", "latent_surface_driver_count"),
    ("fx_vol_contributor_spec", "latent_contributor_spec"),
]
files = subprocess.run(["git", "ls-files", "projects/*.cpp", "projects/*.hpp"],
                       check=True, capture_output=True, text=True).stdout.split()
files += [str(INC / "service/fx_vol_surface_quotes.hpp"), str(SRC / "service/fx_vol_surface_quotes.cpp")]
changed = 0
for f in set(files):
    p = pathlib.Path(f)
    if not p.exists():
        continue
    t = p.read_text()
    n = t
    for a, b in RENAMES:
        n = re.sub(r"(?<![A-Za-z0-9_])" + re.escape(a) + r"(?![A-Za-z0-9_])", b, n) if "/" not in a else n.replace(a, b)
    if n != t:
        p.write_text(n)
        changed += 1
print("renamed in", changed, "files")

# 3. A file that uses the FX quote layer includes its header.
for f in set(files):
    p = pathlib.Path(f)
    if not p.exists() or p.name in ("fx_vol_surface_quotes.hpp", "fx_vol_surface_quotes.cpp"):
        continue
    t = p.read_text()
    if re.search(r"\bfx_vol_(slice_market|slice_quotes|surface_quotes)\b", t) and \
            "service/fx_vol_surface_quotes.hpp" not in t and \
            '#include "ores.analytics.quant/service/latent_surface_generator.hpp"' in t:
        t = t.replace('#include "ores.analytics.quant/service/latent_surface_generator.hpp"\n',
                      '#include "ores.analytics.quant/service/fx_vol_surface_quotes.hpp"\n'
                      '#include "ores.analytics.quant/service/latent_surface_generator.hpp"\n', 1)
        p.write_text(t)
        print("quotes include added:", f)
