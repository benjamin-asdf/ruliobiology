;; # My evolvability angle on ruliobiology
;;
;; ## Evolving the evolver: series overview

^:kindly/hide-code
(ns evolvability-0
  (:require [clojure.java.shell :as sh]
            [clojure.string :as str]
            [scicloj.kindly.v4.kind :as kind]))

^:kindly/hide-code
(kind/md
 (str "Based on: commit "
      (str/trim (:out (sh/sh "git" "rev-parse" "--short" "HEAD")))
      ", " (str/trim (:out (sh/sh "date" "-Iseconds")))))

;; ## Findings so far
;;
;; - **Part 1, a parametric mutator:** an M inside the genome drifts into
;;   mutating one case and evolution stalls; a separate, credited M population
;;   learns nothing measurable, because it cannot see the organism.
;; - **[Part 2, a mutation language](../03-evolvability-2/evolvability_2.html):**
;;   a separate M population, selected by credit, nearly doubles the median
;;   lifetime (1489 against 816). Most of that is not new: Wolfram reports that
;;   several mutations per step help ([2025, appendix](https://writings.stephenwolfram.com/2025/11/whats-special-about-life-bulk-orchestration-and-the-rulial-ensemble-in-biology-and-beyond/#appendix-different-adaptive-strategies)),
;;   and two point mutations per attempt alone reach 1155. What selection on M
;;   adds is a better mix of operations (1463 replayed, against 1172 for random M's
;;   from the same language), with no schedule. Possibly new: operators that read
;;   development leave far more of early development unchanged (26 to 35 rows
;;   against 5), so the conserved development Wolfram explains by selection on E
;;   ([2026](https://writings.stephenwolfram.com/2026/10/endless-forms-most-beautiful-and-most-wonderful-ruliobiology-and-the-theoretical-foundations-of-biological-form/#conservation-of-development-in-rulioorganisms)) can also
;;   come from the mutation process. A tournament between lineages still outweighs
;;   every M.
;;

;; Stephen Wolfram's minimal model of biological evolution
;; ([Why Does Biological Evolution Work?](https://writings.stephenwolfram.com/2024/05/why-does-biological-evolution-work-a-minimal-model-for-biological-evolution-and-other-adaptive-processes/), 2024;
;; [Endless Forms Most Beautiful and Most Wonderful](https://writings.stephenwolfram.com/2026/10/endless-forms-most-beautiful-and-most-wonderful-ruliobiology-and-the-theoretical-foundations-of-biological-form/), 2026)
;; takes a cellular automaton rule as the genome and the pattern it grows as the
;; organism, and selects for lifetime. From that he gets organs, convergent
;; evolution, conserved early development and open-ended progress.
;;
;; Seen as an algorithm, his evolution is one specific search procedure: a **hill
;; climber**. It keeps one genome, changes one random case of the rule at a time,
;; and keeps the change if lifetime does not drop. Biological evolution has more
;; operators than that. Mutation itself varies and evolves. Genomes recombine
;; through sex. Whole organisms merge into new ones through symbiogenesis.
;; Organisms are built from modules that can be reused.
;;
;; This series treats those operators as the variables. The testbed stays
;; Wolfram's: symmetric 5-color cellular automata, fitness = lifetime. His hill
;; climber is the control in every experiment. Each angle swaps in one operator
;; and asks what it changes: how fast evolution climbs, and what kinds of forms
;; come out. Behind all of them stands one question: **what kind of search
;; algorithm is evolution, and which of its parts do the work?**
;;
;; Three names run through the series. **Mut** is the mutation operator, the
;; function that turns a genome into its variants. **M** is the mutation genome:
;; the genome that encodes Mut, when Mut is itself genetic. **E** is the expressed
;; genome, the genotype of the organism, here a cellular automaton rule. Wolfram's
;; Mut is fixed and has no M.
;;
;; ### Where this comes from
;;
;; The series grows out of my notes on *meta-adaptationism*
;; ([metaevolution.org](https://github.com/benjamin-asdf/clj-push3-play/blob/main/ideas/metaevolution.org),
;; [BIG_IDEAS.org](https://github.com/benjamin-asdf/clj-push3-play/blob/main/ideas/BIG_IDEAS.org)).
;; They conjecture that evolvability is itself an adaptation, and speculate that
;; adaptations about adaptations are a source of evolution's creativity. Neither
;; is established; this series is one way of testing the first. Those notes already sketch most of
;; the angles below: a genomic mutation operator, mutation that reads epigenetic
;; marks, a `Compose(A, B)` operator for symbiogenesis, many-sided selection, and
;; Watson's claim that natural selection is divide and conquer rather than hill
;; climbing. Earlier experiments ran on Push programs in
;; [clj-push3-play](https://github.com/benjamin-asdf/clj-push3-play):
;; [dual evolution of M and E](https://github.com/benjamin-asdf/clj-push3-play/blob/main/src/benjamin_schwerdtner/clj_push3_play/mutation/dual.clj)
;; on program-synthesis benchmarks, and
;; [Chaitin's metabiology](https://github.com/benjamin-asdf/clj-push3-play/blob/main/docs/metabiology.md) with algorithmic mutation.
;; Ruliobiology gives these ideas a testbed where the organisms have visible form.
;; The code for this series: [ruliobiology](https://github.com/benjamin-asdf/ruliobiology).
;;
;; | Angle | Operator | Status |
;; |---|---|---|
;; | 1. Meta-evolution | the mutation process evolves | [part 1](../03-evolvability-1/evolvability_1.html) and [part 2](../03-evolvability-2/evolvability_2.html) published |
;; | 2. Modularity | none new: measure modules, then select for them | planned |
;; | 3. Symbiogenesis | merge two organisms into one: does that make divide and conquer possible? | planned |
;; | 4. Sex | recombine two genomes | planned |
;; | 5. Many-sided selection | select E on many contexts instead of one number | planned |

;; ## 1. Meta-evolution: evolving the evolver
;;
;; ### What evolvability means
;;
;; *Evolvability* is the capacity of a lineage to produce heritable variation that
;; selection can use: not how fit an organism is, but how good its genome is at
;; producing fitter descendants. The term has several readings.
;;
;; - **As a quantity.** Houle (1992) measures evolvability as mean-standardised
;;   additive genetic variance: how much a trait can respond to selection right now.
;; - **As a property of the genotype-phenotype map.** Wagner and Altenberg (1996)
;;   define it as the genome's ability to produce adaptive variants, and argue
;;   that it depends on how variation is mapped to form, above all on modularity.
;;   Kirschner and Gerhart (1998) point to the same features in development:
;;   conserved core processes, weak linkage between parts, compartmentation.
;; - **As something that can itself evolve.** Dawkins (1989) introduced *the evolution
;;   of evolvability* after watching his Biomorphs: some embryologies open up far
;;   more forms than others, and lineages with such embryologies would outcompete
;;   the rest over long timescales. Pigliucci (2008) asks whether evolvability is
;;   really selected for or arises as a side effect, and separates the different
;;   meanings of the word.
;; - **Robustness and evolvability.** Andreas Wagner (2008) resolves the apparent
;;   paradox: robustness lets neutral mutations accumulate, which spreads a
;;   population over a neutral network from which more new phenotypes are one
;;   mutation away. Payne and Wagner (2019) review the causes of evolvability and
;;   how they evolve.
;;
;; Wolfram's model already contains the genotype-phenotype route: rules with
;; neutral, unused cases are robust, and drift through them is how his lineages
;; find breakthroughs. This angle tests the other route, the one that acts on the
;; **mutation process itself**:
;;
;; - **Mutator alleles.** In evolving *E. coli* populations, strains with broken
;;   DNA repair rise to high frequency by hitchhiking on the beneficial mutations
;;   they cause (Sniegowski, Gerrish and Lenski 1997; Taddei et al. 1997).
;; - **Localized mutation.** Pathogenic bacteria keep a few highly mutable
;;   *contingency loci* for surface proteins, a mutation spectrum focused where
;;   variation pays (Moxon et al. 1994).
;; - **Evolvability evolving in the lab.** Barnett, Meister and Rainey (2025)
;;   watched bacteria evolve localized hypermutation, the mechanism of
;;   contingency loci, from scratch. Central to this was selection between lineages: a lineage
;;   succeeded by being able to evolve back and forth between two phenotypes. The
;;   hypermutable locus then went on evolving with how often the environment
;;   changed ([PubMed](https://pubmed.ncbi.nlm.nih.gov/39977489/)).
;; - **The limit.** The drift-barrier hypothesis says selection lowers the mutation
;;   rate only until the remaining gain is smaller than genetic drift, so how
;;   precisely mutation can be tuned depends on population size (Lynch 2010; Sung
;;   et al. 2012).
;; - **In evolutionary computation,** [evolution strategies](https://en.wikipedia.org/wiki/Evolution_strategy)
;;   carry their own mutation step sizes in the genome (self-adaptation, reviewed by
;;   Beyer and Schwefel 2002), Altenberg (1994) studies the evolution of
;;   evolvability in genetic programming, and autoconstructive evolution lets
;;   programs produce their own offspring (Spector and Robinson 2002). Chaitin
;;   (2012) models evolution as random algorithmic mutations of programs, with a
;;   fixed mutation distribution.
;;
;; ### Two designs: dual and autoconstructive
;;
;; Evolutionary computation has two ways to let M evolve, and they are two angles
;; on the same idea.
;;
;; - **Autoconstructive evolution.** M lives inside the program it reproduces. In
;;   Spector's Pushpop, a Push program builds its own children, so the code that
;;   varies the genome is part of the genome and is inherited with it (Spector and
;;   Robinson 2002). Self-adaptive evolution strategies
;;   are the simplest version: the mutation step size rides in the genome.
;; - **Dual evolution.** M and E are separate populations. E is selected on
;;   fitness. M is selected on evolvability: on the improvements it produces in
;;   the E's it is applied to. Biology has this too: transposons and phages are
;;   replicators of their own that mutate their hosts.
;;
;; Selection works differently in the two. A linked M is selected only through
;; the fate of its own lineage. A dual M is selected directly, by credit. Which one
;; produces real evolvability is the first question of this angle.
;;
;; ### The experiments
;;
;; - **[Part 1: a parametric mutator](../03-evolvability-1/evolvability_1.html).**
;;   M is a weight per rule case plus a rate, in both designs. The
;;   autoconstructive version, with M inside each E, drifts until it mutates about
;;   one case, and evolution stalls (median final lifetime 4 against 700 for
;;   Wolfram's fixed mutator). With Wolfram's acceptance rule a failed mutation
;;   costs nothing, so nothing holds M in place. The dual version, a separate
;;   population of M's credited for improvements, keeps evolution working but
;;   learns nothing measurable, because an M that cannot see the organism can only
;;   learn what holds for every organism. Dual evolution on Push program-synthesis
;;   benchmarks came out the same way: evolved M against a frozen Mut, 2 wins, 4
;;   losses, 12 ties, and how E was selected mattered far more than M
;;   ([write-up](https://github.com/benjamin-asdf/clj-push3-play/blob/main/docs/propeller-recook.md)).
;; - **[Part 2: a mutation language](../03-evolvability-2/evolvability_2.html).** M becomes a short program over the rule,
;;   with operations such as copy a case, permute colors, or mutate where a case
;;   fires late. It can then target what matters for each rule. When M also
;;   rewrites itself, this becomes autoconstructive evolution in Spector's sense,
;;   and Chaitin's fixed mutation distribution becomes an evolving one. Result:
;;   the separate M population, selected by credit, speeds evolution up (median
;;   final lifetime 1489 against 816), but mostly by making more than one change
;;   per attempt, which Wolfram already showed helps; selection on M adds a better
;;   mix of operations. Those operations spare early development, which may be a
;;   new route to the conserved development Wolfram describes. An M inside the
;;   genome no longer collapses but gains little, and a self-copying `dup`
;;   operation spreads like a transposon. A tournament between lineages outweighs
;;   every M.
;; - **Part 3: M reads marks.** Third-order evolvability from my notes: M sees
;;   marks on E, such as how long each case has gone unchanged or whether the
;;   lineage is stagnating. An M that learns to spare old cases would be Wolfram's
;;   conserved early development, produced as an adaptation of M rather than
;;   observed as a fact about E.

;; ## 2. Modularity
;;
;; Wolfram's evolved organisms contain "organs": the same local structure,
;; repeated, joined by irregular tissue. A module in this model is a set of rule
;; cases that produces one such structure and is not used by the rest of the
;; pattern.
;;
;; - **Measure first.** Count repeated structures, find the cases each one uses,
;;   and check how separate those case sets are. This needs no new evolution, only
;;   the organisms the other experiments already produce.
;; - **Then select for it.** In networks and circuits, modularity evolves when the
;;   goal keeps changing (Kashtan and Alon 2005) or when connections cost something
;;   (Clune, Mouret and Lipson 2013). The analog here: alternate the fitness
;;   between lifetime and width, and see whether case sets become more separate.
;;
;; Modularity and merging may depend on each other in both directions. Organisms
;; with separable parts can be merged without breaking, and merged organisms are
;; modular by construction, since each part comes from a different ancestor.
;; Which way the arrow points is the question of the next angle.

;; ## 3. Symbiogenesis: does it make divide and conquer possible?
;;
;; Eukaryotic cells arose when one cell took up another, which became the
;; mitochondrion (Margulis, published as Sagan 1967). Maynard Smith and Szathmáry
;; (1995) count such mergers among the major transitions of evolution: units that
;; once lived alone become parts of a new whole.
;;
;; Richard Watson's *Compositional Evolution* (2006) reads this as an algorithm.
;; On test problems built from parts that depend on each other in a hierarchy
;; (Watson, Hornby and Pollack 1998), a hill climber needs exponential time. An
;; algorithm that evolves units separately and merges the successful ones (Watson
;; and Pollack 2003) solves them in polynomial time, the way divide and conquer
;; does. Valiant (2009) frames evolution as a learning algorithm and asks which
;; problems it can solve efficiently at all. So the question for this angle: **does
;; symbiogenesis turn evolution from a hill climber into divide and conquer, and
;; does it produce modular organisms along the way?**
;;
;; This model has a natural merge operator. A rule uses only some of its cases
;; while its pattern develops; mutating the others changes nothing. If two
;; organisms use mostly different cases, a merged rule can take A's outcomes on
;; A's cases and B's on B's, and both developmental programs live on in one
;; genome. A second variant merges the seeds: both organisms start side by side
;; and their patterns interact.
;;
;; - **The divide.** Evolve small organisms separately, each a lineage of its own.
;; - **The conquer.** Merge pairs, keep a merger when it lives longer than either
;;   partner, and merge the mergers again.
;; - **The comparison.** Wolfram's hill climber at the same number of attempts, and
;;   the modularity measures from angle 2 applied to the merged organisms.
;;
;; Two outcomes are possible. If the lifetime landscape breaks into building
;; blocks, sets of cases that keep doing their job inside another organism,
;; merging should beat the hill climber. If it does not, that is a result too:
;; computational irreducibility would block the decomposition. Wolfram observes
;; that parts of an organism behave differently in isolation than in the whole,
;; which points toward the second answer, and where the two case sets overlap is
;; where it will show.

;; ## 4. Sex
;;
;; Recombination needs a population: a child takes each case's outcome from one
;; of two parents. It is the small-scale relative of symbiogenesis: it mixes
;; parts of two genomes instead of joining two whole ones. Two predictions from
;; theory:
;;
;; - **Mixability.** Livnat, Papadimitriou et al. (2008) argue that sex selects not
;;   for the fittest genome but for genes that work well in many genetic
;;   backgrounds. Here: cases whose outcome keeps working when moved into other
;;   organisms.
;; - **Evolution as learning.** Chastain et al. (2014) show that evolution with sex
;;   behaves, under weak selection, like the multiplicative weights algorithm,
;;   a standard learning algorithm. That makes sex comparable, operator for operator, to the hill
;;   climber.

;; ## 5. Many-sided selection
;;
;; Wolfram selects E on one number, lifetime from a single black cell. Natural
;; selection is many-sided: an organism has to do well across many situations.
;; Evolutionary computation has methods for that. Pareto coevolution keeps every
;; individual that no other individual dominates, i.e. none does at least as well
;; in every context and better in one (Ficici and Pollack 2001), and the contexts
;; can be organised into the underlying dimensions of a game (Bucci, Pollack and
;; de Jong 2004). Lexicase selection picks parents case by case, so a specialist that
;; is best on a few cases survives (Helmuth, Spector and Matheson 2015).
;;
;; The natural contexts in this model are seeds: lifetime grown from one black
;; cell, from two cells, from a short random row. The questions:
;;
;; - Do organisms selected across many seeds look different from Wolfram's,
;;   more modular perhaps, because each part has to work in several situations?
;; - Does many-sided selection make M pay off? On the Push benchmarks, how E was
;;   selected mattered more than anything M did. With lexicase selection E keeps
;;   more partial solutions alive, which gives M more to work with.

;; ## References
;;
;; **Wolfram**
;;
;; - Wolfram, S. (2024). [Why Does Biological Evolution Work? A Minimal Model for Biological Evolution and Other Adaptive Processes](https://writings.stephenwolfram.com/2024/05/why-does-biological-evolution-work-a-minimal-model-for-biological-evolution-and-other-adaptive-processes/).
;; - Wolfram, S. (2026). [Endless Forms Most Beautiful and Most Wonderful: Ruliobiology and the Theoretical Foundations of Biological Form](https://writings.stephenwolfram.com/2026/10/endless-forms-most-beautiful-and-most-wonderful-ruliobiology-and-the-theoretical-foundations-of-biological-form/).
;;
;; **Evolvability and the mutation process**
;;
;; - Altenberg, L. (1994). The evolution of evolvability in genetic programming. In K. E. Kinnear (ed.), *Advances in Genetic Programming*, 47–74. MIT Press.
;; - Barnett, M., Meister, L. and Rainey, P. B. (2025). Experimental evolution of evolvability. *Science* 387, eadr2756. [PubMed 39977489](https://pubmed.ncbi.nlm.nih.gov/39977489/).
;; - Beyer, H.-G. and Schwefel, H.-P. (2002). Evolution strategies: a comprehensive introduction. *Natural Computing* 1, 3–52.
;; - Chaitin, G. (2012). *Proving Darwin: Making Biology Mathematical*. Pantheon.
;; - Dawkins, R. (1989). The evolution of evolvability. In C. G. Langton (ed.), *Artificial Life*, 201–220. Addison-Wesley.
;; - Houle, D. (1992). Comparing evolvability and variability of quantitative traits. *Genetics* 130, 195–204.
;; - Kirschner, M. and Gerhart, J. (1998). Evolvability. *PNAS* 95, 8420–8427.
;; - Lynch, M. (2010). Evolution of the mutation rate. *Trends in Genetics* 26, 345–352.
;; - Moxon, E. R., Rainey, P. B., Nowak, M. A. and Lenski, R. E. (1994). Adaptive evolution of highly mutable loci in pathogenic bacteria. *Current Biology* 4, 24–33.
;; - Payne, J. L. and Wagner, A. (2019). The causes of evolvability and their evolution. *Nature Reviews Genetics* 20, 24–38.
;; - Pigliucci, M. (2008). Is evolvability evolvable? *Nature Reviews Genetics* 9, 75–82.
;; - Sniegowski, P. D., Gerrish, P. J. and Lenski, R. E. (1997). Evolution of high mutation rates in experimental populations of *E. coli*. *Nature* 387, 703–705.
;; - Spector, L. and Robinson, A. (2002). Genetic programming and autoconstructive evolution with the Push programming language. *Genetic Programming and Evolvable Machines* 3, 7–40.
;; - Sung, W., Ackerman, M. S., Miller, S. F., Doak, T. G. and Lynch, M. (2012). Drift-barrier hypothesis and mutation-rate evolution. *PNAS* 109, 18488–18492.
;; - Taddei, F., Radman, M., Maynard-Smith, J., Toupance, B., Gouyon, P. H. and Godelle, B. (1997). Role of mutator alleles in adaptive evolution. *Nature* 387, 700–702.
;; - Wagner, A. (2008). Robustness and evolvability: a paradox resolved. *Proceedings of the Royal Society B* 275, 91–100.
;; - Wagner, G. P. and Altenberg, L. (1996). Perspective: complex adaptations and the evolution of evolvability. *Evolution* 50, 967–976.
;;
;; **Modularity, symbiogenesis, sex, composition, selection**
;;
;; - Bucci, A., Pollack, J. B. and de Jong, E. D. (2004). Automated extraction of problem structure. In *Genetic and Evolutionary Computation – GECCO 2004*, LNCS 3102, 501–512. Springer.
;; - Chastain, E., Livnat, A., Papadimitriou, C. and Vazirani, U. (2014). Algorithms, games, and evolution. *PNAS* 111, 10620–10623.
;; - Ficici, S. G. and Pollack, J. B. (2001). Pareto optimality in coevolutionary learning. In *Advances in Artificial Life (ECAL 2001)*, LNCS 2159, 316–325. Springer.
;; - Helmuth, T., Spector, L. and Matheson, J. (2015). Solving uncompromising problems with lexicase selection. *IEEE Transactions on Evolutionary Computation* 19, 630–643.
;; - Clune, J., Mouret, J.-B. and Lipson, H. (2013). The evolutionary origins of modularity. *Proceedings of the Royal Society B* 280, 20122863.
;; - Kashtan, N. and Alon, U. (2005). Spontaneous evolution of modularity and network motifs. *PNAS* 102, 13773–13778.
;; - Livnat, A., Papadimitriou, C., Dushoff, J. and Feldman, M. W. (2008). A mixability theory for the role of sex in evolution. *PNAS* 105, 19803–19808.
;; - Maynard Smith, J. and Szathmáry, E. (1995). *The Major Transitions in Evolution*. W. H. Freeman.
;; - Sagan, L. (1967). On the origin of mitosing cells. *Journal of Theoretical Biology* 14, 225–274.
;; - Valiant, L. G. (2009). Evolvability. *Journal of the ACM* 56, article 3.
;; - Watson, R. A. (2006). *Compositional Evolution: The Impact of Sex, Symbiosis, and Modularity on the Gradualist Framework of Evolution*. MIT Press.
;; - Watson, R. A., Hornby, G. S. and Pollack, J. B. (1998). Modeling building-block interdependency. In *Parallel Problem Solving from Nature V*, LNCS 1498, 97–106. Springer.
;; - Watson, R. A. and Pollack, J. B. (2003). A computational model of symbiotic composition in evolutionary transitions. *BioSystems* 69, 187–209.
