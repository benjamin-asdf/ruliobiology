# ruliobiology

Re-cooking and extending loose threads from Stephen Wolfram's biology posts
(minimal model of evolution: genotype = cellular automaton rule, phenotype = its
pattern, fitness = lifetime).

The posts are published on my blog: [My Evolvability Angle on
Ruliobiology](https://benjamin-schwerdtner.de/evolvability-angle-on-ruliobiology.html),
with the [series
overview](https://benjamin-schwerdtner.de/ruliobiology/03-evolvability-0/evolvability_0.html),
[part 1: a parametric
mutator](https://benjamin-schwerdtner.de/ruliobiology/03-evolvability-1/evolvability_1.html)
and [part 2: a mutation
language](https://benjamin-schwerdtner.de/ruliobiology/03-evolvability-2/evolvability_2.html).
More at [benjamin-schwerdtner.de](https://benjamin-schwerdtner.de/).

Compute budget: every development iteration under 1 s, every final experiment
run under 10 min. Final runs cache their results in `out/` (git-ignored); posts
only read the cache.

## Posts

| Post | Tooling | Thread |
|---|---|---|
| `posts/01-lifetime-gaps/post.nb` (+ `post.html`) | plain Wolfram Language | Which lifetimes never occur, and do richer seeds fill the holes? |
| `posts/02-exact-lifetime/exact_lifetime.html` | Clojure + Wolframite + Clay | Can adaptive evolution hit an exact lifetime? |
| `posts/03-evolvability-0/evolvability_0.html` | Clay (text only) | My evolvability angle on ruliobiology: series overview (meta-evolution, modularity, symbiogenesis, sex, divide and conquer) |
| `posts/03-evolvability-1/evolvability_1.html` | Clojure simulator + Wolframite + Clay | My evolvability angle on ruliobiology, part 1: what happens when the mutator itself evolves? |
| `posts/03-evolvability-2/evolvability_2.html` | Clojure simulator + Wolframite + Clay | My evolvability angle on ruliobiology, part 2: a mutation language that reads the organism |
| `posts/04-recombination-schemes/recombination.html` | Clojure simulator + Wolframite + Clay | The space of all possible recombination schemes: sex and symbiogenesis by enumeration: three scheme families (4,311 schemes on 552 crosses), every possible child of 22 cousin pairs, all small finite-state machines, then adaptive evolution |

## Layout

- `wl/Ruliobiology.wl`: shared package (`Lifetime`, `AdaptiveRun`, `ExactTargetRun`, `SymmetricOutcomes`, `PatternPlot`).
- `scripts/`: final runs in Wolfram Language.
- `src/ruliobiology/`: Clojure experiment and Clay render entry points.
- `notebooks/`: Clay notebooks.

## Rebuild

Requires an activated Wolfram Engine (15.0, `/opt/WolframEngine`).

```sh
# Post 1: final run, about 2 min, then build in a few seconds
wolframscript -file scripts/lifetime_gaps.wls
wolframscript -file posts/01-lifetime-gaps/build.wls "commit $(git rev-parse --short HEAD), $(date -Iseconds)"

# Post 2: final run, about 1.5 min (dev variant: replace final with dev, under 1 s), then render
export WOLFRAM_INSTALL_PATH=/opt/WolframEngine
clojure -M:dev -m ruliobiology.exact-lifetime final
clojure -M:dev -m ruliobiology.render

# Post 3: final run, about 2 min (dev: replace final with dev), lifetime cross-check, render
clojure -M:dev -m ruliobiology.evolvability final
clojure -M:dev -m ruliobiology.check-lifetime
clojure -M:dev -m ruliobiology.render evolvability-1
clojure -M:dev -m ruliobiology.evolvability-2 final   # part 2
clojure -M:dev -m ruliobiology.render evolvability-2
clojure -M:dev -m ruliobiology.render evolvability-0   # series overview

# Post 4: enumeration about 6 min, evolution test about 9 min (dev: replace final with dev), render
clojure -M:dev -m ruliobiology.recombination final
clojure -M:dev -m ruliobiology.recombination final evolution
clojure -M:dev -m ruliobiology.recombination-complete final   # all children of cousin pairs, all small machines, about 2 min
clojure -M:dev -m ruliobiology.render recombination
```

`scripts/check_symmetric_k2r2.wls` reproduces Wolfram's published count (77,624
finite-lifetime symmetric 2-color radius-2 rules, maximum lifetime 65) in about 50 s.
