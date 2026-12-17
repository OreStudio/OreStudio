import pathlib
import re
import subprocess

Q = pathlib.Path("projects/ores.analytics/quant")
INC = Q / "include/ores.analytics.quant"
SRC = Q / "src"


def edit(path, old, new, count=1):
    p = pathlib.Path(path)
    t = p.read_text()
    assert t.count(old) == count, (str(path), old[:70], t.count(old))
    p.write_text(t.replace(old, new))


def sub_all(path, pairs):
    p = pathlib.Path(path)
    t = p.read_text()
    for a, b in pairs:
        t = re.sub(a, b, t)
    p.write_text(t)


# The correlation helper is the pattern's, so it loses its FX name.
subprocess.run(["git", "mv", str(INC / "math/fx_vol_surface_correlation.hpp"),
                str(INC / "math/latent_surface_correlation.hpp")], check=True)
subprocess.run(["git", "mv", str(SRC / "math/fx_vol_surface_correlation.cpp"),
                str(SRC / "math/latent_surface_correlation.cpp")], check=True)
for f in subprocess.run(["git", "ls-files", "projects/*.cpp", "projects/*.hpp"], check=True,
                        capture_output=True, text=True).stdout.split():
    p = pathlib.Path(f)
    if not p.exists():
        continue
    t = p.read_text()
    n = (t.replace("math/fx_vol_surface_correlation.hpp", "math/latent_surface_correlation.hpp")
          .replace("ORES_ANALYTICS_QUANT_MATH_FX_VOL_SURFACE_CORRELATION_HPP",
                   "ORES_ANALYTICS_QUANT_MATH_LATENT_SURFACE_CORRELATION_HPP"))
    n = re.sub(r"\bfx_vol_surface_correlation\b", "latent_surface_correlation", n)
    if n != t:
        p.write_text(n)

# The generator: an underlying, not a spot.
GH = INC / "service/latent_surface_generator.hpp"
GC = SRC / "service/latent_surface_generator.cpp"
edit(GH, "@brief How the state of a synthetic FX volatility surface moves.",
     "@brief How the state of a latent volatility surface moves.")
edit(GH, "@brief The correlation of the shocks: spot first,",
     "@brief The correlation of the shocks: the underlying's first,")
edit(GH, "@brief A synthetic FX volatility surface: an SSVI surface whose parameters evolve.",
     "@brief A latent volatility surface: an SSVI surface whose parameters evolve.")
sub_all(GH, [(r"\bspot_shock\b", "underlying_shock"),
             (r"spot's and the exact transition", "the underlying's and the exact transition"),
             (r"besides spot's\.", "besides the underlying's."),
             (r"The standard normal spot's own step drew, so the surface moves with\n(\s*\*) spot by the correlation\.",
              r"The standard normal the underlying's own step drew, so the surface\n\1 moves with its underlying by the correlation.")])
sub_all(GC, [(r"\bspot_shock\b", "underlying_shock"),
             (r"\"The correlation is \{\}x\{\}; spot,", "\"The correlation is {}x{}; the underlying,"),
             (r"so the first shock is spot's own\.", "so the first shock is the underlying's own.")])

# The observer reads how far a point sits from ATM, whatever its quoting convention.
edit(GH, "/// How much larger the noise is on a wing: a factor of (1 + wing_widening * (0.5 - delta)).",
     "/// How much larger the noise is on a wing: a factor of (1 + wing_widening * wing), where a\n"
     "    /// point's wing is its distance from ATM in [0, 0.5].")
edit(GH, " * @param delta The point's delta, in (0, 0.5]; 0.5 for ATM.",
     " * @param wing How far the point sits from ATM, in [0, 0.5]: zero at ATM, and 0.5 minus the\n"
     " * delta of a point quoted by delta.")
sub_all(GH, [(r"(observe_contributor_point\(double clean,\n\s*)double delta,", r"\1double wing,")])
sub_all(GC, [(r"double delta,", "double wing,"),
             (r"\(0\.5 - delta\)", "wing")])

# The block's anchor is the underlying.
BH = INC / "domain/latent_surface_block.hpp"
BC = SRC / "domain/latent_surface_block.cpp"
edit(BH, "@brief The block a synthetic volatility surface declares with the spot it quotes.",
     "@brief The block a latent volatility surface declares with the underlying it is struck against.")
sub_all(BH, [(r"and the spot is its anchor", "and the underlying is its anchor"),
             (r"correlation with the spot's is", "correlation with the underlying's is"),
             (r"@param spot The anchor spot's series id\.", "@param underlying The anchor underlying's series id."),
             (r"@param spot_variance The correlation of spot with", "@param underlying_variance The correlation of the underlying with"),
             (r"@param spot_skew The correlation of spot with", "@param underlying_skew The correlation of the underlying with"),
             (r"std::uint64_t spot,", "std::uint64_t underlying,"),
             (r"double spot_variance,", "double underlying_variance,"),
             (r"double spot_skew,", "double underlying_skew,")])
sub_all(BC, [(r"std::uint64_t spot,", "std::uint64_t underlying,"),
             (r"double spot_variance,", "double underlying_variance,"),
             (r"double spot_skew,", "double underlying_skew,"),
             (r"\(segments, spot_variance, spot_skew,", "(segments, underlying_variance, underlying_skew,"),
             (r"block\.anchor = spot;", "block.anchor = underlying;")])

# Callers of the observer pass the wing: the emitter from the point's delta, the tests from theirs.
edit("projects/ores.synthetic/api/src/feeds/fx_vol_surface_emitter.cpp",
     "clean_[local], point.delta, years,", "clean_[local], 0.5 - point.delta, years,")
T = Q / "tests/latent_surface_generator_tests.cpp"
t = T.read_text()


def wing(m):
    d = float(m.group(2))
    w = round(0.5 - d, 10)
    return f"{m.group(1)}{w:g},"


t2 = re.sub(r"(observe_contributor_point\(\s*[^,]+,\s*)([0-9.]+),", wing, t)
assert t2 != t
T.write_text(t2)
print("ok")
