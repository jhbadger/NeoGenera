
## Putting codon usage to work: scoring candidate genes

We now have two kinds of evidence about each ORF, its length and its codon usage. Train the usage table on the three confident genes (the ones of at least 100 amino acids), then score every ORF of 30 amino acids or more by the mean per-codon log-odds of its codons under the genome's usage table against uniform usage (a pseudocount of one keeps unseen codons from producing minus infinity):

```lisp
(defvar *total* (loop for v being the hash-values of *usage* sum v))

(defun llr (dna)
  "Mean per-codon log-odds of DNA under the usage table versus uniform usage."
  (let* ((cs (butlast (codons-of dna))) (s 0.0))
    (dolist (c cs)
      (incf s (- (log (/ (+ 1.0 (gethash c *usage* 0)) (+ 61.0 *total*)))
                 (log (/ 1.0 61)))))
    (/ s (length cs))))

(dolist (o (find-orfs *genome* :min-length 30 :both-strands t))
  (let* ((dna (subseq (bioseq-residues *genome*) (orf-start o) (orf-end o)))
         (dna (if (= (orf-strand o) 1) dna (reverse-complement dna))))
    (format t "~A ~6,2F ~A~%" o (llr dna) (if (truth-hit-p o) "PLANTED" ""))))
```

```text
#<ORF 8..161 + frame 2 50aa>  -0.27 
#<ORF 90..222 - frame 2 43aa>  -0.30 
#<ORF 94..547 + frame 1 150aa>   0.48 PLANTED
#<ORF 622..901 + frame 1 92aa>   0.37 PLANTED
#<ORF 814..907 - frame 1 30aa>  -0.70 
#<ORF 818..917 + frame 2 32aa>  -0.44 
#<ORF 830..971 - frame 0 46aa>  -0.35 
#<ORF 1018..1621 - frame 1 200aa>   0.50 PLANTED
#<ORF 1603..1858 + frame 1 84aa>  -0.37 
#<ORF 1689..1872 + frame 0 60aa>   0.39 PLANTED
#<ORF 1801..1903 - frame 1 33aa>  -0.32 
#<ORF 1844..2015 - frame 0 56aa>  -0.33 
#<ORF 1890..2094 + frame 0 67aa>  -0.51 
#<ORF 1916..2057 + frame 2 46aa>  -0.49 
#<ORF 1956..2319 - frame 2 120aa>   0.55 PLANTED
#<ORF 2045..2222 - frame 0 58aa>  -0.45 
#<ORF 2379..2607 - frame 2 75aa>   0.39 PLANTED
```

(The line format is mine; the scores are the real output. The ORF printing is the toolkit's.) The separation is complete: every planted gene scores above +0.37 and every spurious ORF below -0.27, even though three of the planted genes (92, 60 and 75 amino acids) were not in the training set and are too short for a pure length threshold. Codon usage resolves what length could not, including the 84-amino-acid "shadow" ORF that overlaps a real gene. It is a toy, of course: the planted bias is strong and the spurious ORFs are random. In real genomes the two distributions overlap, but the principle is the one used by gene finders such as GeneMark and Glimmer, which do this with higher-order Markov models.

## The remaining workflows

### Primer design

`design-primers` proposes PCR primer pairs flanking a target region of a template: it considers forward primers upstream of the target and reverse primers downstream (within 150 bases), keeps the 18 to 25-mers with 40 to 60 percent GC, melting temperature between 52 and 66, a G or C at the 3' end, no runs of four identical bases and little self-complementarity, and ranks pairs by the melting-temperature difference. Each pair is a `primer-pair` object:

```lisp
(rng-seed 8)
(defvar tmpl (random-dna 400))
(design-primers tmpl 150 250 :count 2)
```

```text
(#<PRIMER-PAIR AAGCTGTCCGCAAGCTCAG / ACCATTCCGACCGAAGTCG product 162bp>
 #<PRIMER-PAIR ACAAGCTGTCCGCAAGCTC / ACCATTCCGACCGAAGTCG product 164bp>)
```

The target is bases 150 to 250 of the template; the first pair brackets it with a product of 162 bases. The accessors are `primer-pair-forward`, `primer-pair-reverse` (already reverse-complemented, written 5' to 3' as you would order it), `primer-pair-forward-start`, `primer-pair-reverse-end`, `primer-pair-product-size` and `primer-pair-tm-difference`. Always verify a design: the forward primer must occur in the template where it says it does, which `(subseq tmpl (primer-pair-forward-start p) ...)` confirms, and the reverse primer's reverse complement must occur downstream.

### Enrichment

Given a list of selected genes (say, those up-regulated in an experiment), a background (all genes tested) and annotation categories (an alist from category name to its genes), `enrichment` asks, for each category, whether the selected genes contain more of its members than chance would: a one-sided Fisher exact test, with Benjamini-Hochberg correction across categories (`:adjust` selects another method). It uses `fisher-exact` and `p-adjust` from the statistics library.

```lisp
(enrichment '("g1" "g2" "g3")
            '("g1" "g2" "g3" "g4" "g5" "g6" "g7" "g8" "g9" "g10")
            '(("kinase" "g1" "g2" "g3" "g9")
              ("transport" "g4" "g5" "g6" "g7")
              ("other" "g8" "g10")))
```

```text
(("kinase" 3 4 #<+Infinity> 0.03333333333333344 0.10000000000000031)
 ("other" 0 2 0.0 1.0 1.0)
 ("transport" 0 4 0.0 1.0 1.0))
```

Each row is `(category overlap size odds-ratio p adjusted-p)`, sorted by p. All three selected genes are kinases, so the odds ratio is infinite (no selected gene lies outside the category) and the Fisher p value is 0.033; after correcting for the three categories tested it is 0.1, no longer significant at 5 percent. That is the point of the correction: with only three genes selected, no category can be convincing, and testing many categories at once makes some look good by luck. The Data Analysis chapter covers `p-adjust` and the interpretation.

### External programs

For anything the toolkit does not do (BLAST searches of large databases, mapping long reads, sorting and indexing BAM files), there is a safe layer for running other programs. `run-tool` starts a program with an *argument list*; no shell is involved, so spaces and shell metacharacters in file names are harmless, and the program name is validated. A missing program or a non-zero exit is an error unless you pass `:check nil`. It returns a `tool-result`, and `tool-lines` splits the output into lines:

```lisp
(tool-available-p "blastn")                         ; NIL on the machine I tested on
(tool-lines (run-tool "echo" '("hi there")))        ; ("hi there")
(run-tool "no-such-prog-xyz" '("a"))                ; error: Program no-such-prog-xyz was not found on PATH
(run-tool "echo; ls" '("a"))                        ; error: Refusing to run program named "echo; ls"
```

The wrappers parse the output of the common programs into structures. I did not have BLAST, minimap2 or samtools installed, so I tested the parsers on hand-written output lines rather than on real runs. `parse-blast-tabular` reads BLAST's tabular format (`-outfmt 6`), and `blast-best-hits` keeps the best hit per query:

```lisp
(let ((hits (parse-blast-tabular
              (list "# comment"
                    (tabs "q1" "sbj9" "98.5" "200" "3" "0" "1" "200" "501" "700" "1e-90" "350.5")
                    (tabs "q1" "sbj2" "80.0" "150" "30" "0" "1" "150" "10" "159" "2e-20" "90")
                    (tabs "q2" "sbj1" "100.0" "50" "0" "0" "1" "50" "1" "50" "1e-20" "95")))))
  (list hits (blast-best-hits hits)))
```

```text
(#<BLAST q1 -> sbj9 98.5% 200 e=1.0e-90> #<BLAST q1 -> sbj2 80.0% 150 e=2.0e-20> #<BLAST q2 -> sbj1 100.0% 50 e=1.0e-20>)
(#<BLAST q1 -> sbj9 98.5% 200 e=1.0e-90> #<BLAST q2 -> sbj1 100.0% 50 e=1.0e-20>)
```

On a machine that has the programs, the one-call forms are `(run-blast "blastn" "query.fa" "db" :evalue 1e-5 :max-targets 10)`, `(run-minimap2 "ref.fa" "reads.fq" :preset "map-ont")` (giving `paf-record` structures, parsed from PAF by `parse-paf`), `(samtools-depth "x.bam" :region "chr1:1-1000")` and `(samtools-view "x.bam")`. I describe their signatures from the source and manual and have not run them.

> **Note**: the "no shell, ever" rule is a design decision, not a convenience. A sequence identifier or file name taken from a data file must never reach a shell, so `run-tool` uses `execvp` directly with the arguments you give. Keep to it in your own wrappers.

## The interactive viewers

In the window system, any value that is a sequence, alignment, tree, feature or ORF is a *presentation*: it prints as clickable text in the Listener, and clicking offers commands specific to its type. Four viewers show them at length: `show-sequence` opens a sequence in a window with every residue clickable (describe it, translate from there, reverse-complement the next 30 bases), `show-alignment` shows an alignment with clickable columns, `show-tree` shows a tree in which clicking a clade zooms to it and the menu offers the Newick text, the leaves and the height, and `show-features` lists features. `:bio-view expr` (and `bio-view` from Lisp) opens whatever an expression returns in the right viewer:

```lisp
(show-sequence *genome* :features *cds*)
(show-alignment *al*)
(show-tree (tree-from-sequences taxa))
(show-features *cds*)
```

These are interactive and I could not run them in a headless session, so I describe them from the manual and the source; without a window system the viewers print text. The viewers are the reason that the toolkit's return values are objects rather than strings: the alignment you just computed is clickable because it is an `alignment`, not because someone formatted it.

## Putting it together: a checklist for a new sequence

When you meet a new sequence, this is a sensible order of operations, and each step is one or two calls you have now seen:

1. **Describe it.** Length, alphabet, `base-counts`, `gc-content`, `gc-windows` for heterogeneity. A sudden change in GC suggests a different origin (a horizontally transferred island or a contaminant).
2. **Check it.** Does `translate` of what should be a gene show stops in the middle? Try the other genetic tables (`:table 4` or `2` for mitochondria).
3. **Find structure.** `find-orfs` on both strands with a threshold matched to your tolerance for false positives; `annotate-orfs` to turn them into features; `feature-sequence` plus `translate` to check each one.
4. **Compare.** `align` against the nearest relative; look at identity, the gap structure and the transition-to-transversion ratio; `seeded-search` or an external BLAST for database-scale comparison.
5. **Look for motifs and sites.** `find-iupac-motif`, `make-pwm` and `pwm-scan`, `regex-find-all`.
6. **Place it.** `distance-matrix`, `neighbor-joining` or `upgma`, `tree-newick`.
7. **Summarise in a data frame** and use the statistical tools of the Data Analysis chapter to decide what is signal.

## Exercises

1. **Codon bias dial.** In `pick-codon`, change the probability 0.6 to 0.9 and rebuild the genome with the same seed, then recompute the RSCU table. What happens to the mean RSCU of the preferred codons and of the others? Predict first: with strong bias, nearly every codon is the preferred one, so the preferred codons' RSCU approaches the number of synonymous codons of its amino acid, and the others fall toward zero. Check that the chi-square test for leucine becomes more extreme.

2. **Restriction map.** Use `find-iupac-motif` with `:both-strands t` to find `GAATTC` (EcoRI), `GGATCC` (BamHI) and `AAGCTT` (HindIII) in a random 3,000-base sequence from `(random-dna 3000)`. Because all three are palindromes, each site is reported on both strands, so deduplicate before counting. The expected number of sites per enzyme is 3000/4096, which is about 0.7; repeat with ten seeds and compare your mean with it. Then use `merge-intervals`/`interval-complement` on the cut positions to list the fragment lengths for one sequence.

3. **A better gene finder.** Combine the length and codon evidence. Compute the `llr` score of every ORF of at least 30 amino acids, add it as a column to the `*tab*` data frame from the ORFs section, and use `df-filter` or a plain `loop` to report the ORFs with a positive score. Check against `*truth*`. Then break the method: rebuild the genome with the preferred-codon probability 0.2 and see when the planted genes stop separating from the spurious ones. At what bias does it fail?

4. **Skew.** Build a 4,000-base sequence in which the first half is G-rich (`:gc` 0.55 with a surplus of G) and the second half C-rich, by concatenating two sequences you have generated and biased by replacing a fraction of one base with another. Use `gc-skew`, which takes optional start and end positions, over consecutive windows of your own (`gc-windows` returns only GC content), and find the position at which the skew changes sign. This is how the origin and terminus of replication are located in real bacterial genomes.

5. **Alignment parameters.** Align `*gene*` against `*copy2*` for gap-open penalties 2, 5, 10, 20 and 40, and tabulate the score and the number of gap characters in a data frame with `make-dframe`. At what penalty does the aligner switch from scattering gaps to the single nine-base gap? Then repeat with the transition-friendly matrix from the scoring-matrix section and compare the scores.

The built-in manual for this area is `:doc bio-manual`, and the design notes are in `docs/design/bio.md`. To turn a worked example like this chapter's into a re-runnable report with figures and tables, see `:doc notebook-manual`; the statistics and data frames used along the way are in `:doc data-analysis-manual`.
