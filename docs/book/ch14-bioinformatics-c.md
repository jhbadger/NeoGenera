
## Pairwise alignment

Two homologous sequences, descended from a common ancestor, differ by substitutions and by insertions and deletions. **Alignment** inserts gaps so that the residues that share an origin line up in columns, and scores the result: matches earn points, mismatches and gaps cost them. The best-scoring alignment is the one that explains the differences with the fewest, cheapest events.

`align` takes two sequences (strings or `bioseq`s) and returns an `alignment`. Three modes are available through `:mode`:

| Mode | Algorithm | Use it for |
|---|---|---|
| `:global` (default) | Needleman-Wunsch | two sequences of similar length that are related along their whole length |
| `:local` | Smith-Waterman | finding the best matching region, such as a shared domain, inside longer sequences |
| `:semiglobal` | free end gaps | placing a short sequence (a read, a primer) inside a long one |

The model has affine gap penalties: a gap of length k costs `gap-open + (k - 1) * gap-extend`. Opening a gap is expensive (the default is 10) and extending it is cheap (default 1), because a single insertion or deletion event commonly spans several bases. The scores come from a scoring matrix: BLOSUM62 for proteins by default (also `*pam250*`), a +5 match and -4 mismatch matrix for nucleotides (`(nucleotide-matrix match mismatch)` makes others). The alphabet is detected from the sequences.

### A first example by hand

The textbook example aligns `GATTACA` with `GCATGCT`, scoring +1 for a match, -1 for a mismatch and -1 per gap base:

```lisp
(defun show (al &rest keys) (princ (apply #'alignment-string al keys)) (terpri))

(show (align "GATTACA" "GCATGCT" :mode :global
             :matrix (nucleotide-matrix 1 -1) :gap-open 1 :gap-extend 1))
```

```text
Score 0, identity 50.0%, 2 gaps

       1 G-ATTACA 7
         | | | | 
       1 GCA-TGCT 7

```

The report gives the score, the identity (columns with identical residues over alignment length) and the number of gap characters, then the aligned blocks with the coordinates of the first and last residue of each row. The middle line is the match line: a bar for an identity. Count it by hand: four matches (+4), two mismatches (-2), two gap positions (-2): total zero. Notice there is more than one alignment with this score; the traceback picks one.

A **local** alignment finds the best region only. With +3 for a match, -3 for a mismatch and gaps at 2 + 2 (k - 1):

```lisp
(show (align "TGTTACGG" "GGTTGACTA" :mode :local
             :matrix (nucleotide-matrix 3 -3) :gap-open 2 :gap-extend 2))
```

```text
Score 13, identity 83.3%, 1 gaps

       2 GTT-AC 6
         ||| ||
       2 GTTGAC 7

```

`GTT-AC` against `GTTGAC`: five matches at +3 is 15, one gap at -2 gives 13. The flanking `TG...GG` and `GG...TA` are left out because including them would lower the score.

Proteins use BLOSUM62, which scores each pair of amino acids by how often they replace each other in conserved blocks of real proteins (`W` against `W` scores 11, `A` against `R` scores -1: `(score-pair *blosum62* #\W #\W)`). Local and global alignment of the same pair differ a lot:

```lisp
(show (align "HEAGAWGHEE" "PAWHEAE" :mode :local :gap-open 8 :gap-extend 8)
      :matrix *blosum62*)
(show (align "HEAGAWGHEE" "PAWHEAE" :mode :global :gap-open 8 :gap-extend 8)
      :matrix *blosum62*)
```

```text
Score 20, identity 80.0%, 1 gaps

       5 AWGHE 9
         || ||
       2 AW-HE 5

Score -8, identity 30.0%, 3 gaps

       1 HEAGAWGHEE 10
             ||   |
       1 --P-AWHEAE 7

```

The local alignment is the famous example from Durbin and others: `AW-HE` scores 4 + 11 - 8 + 8 + 5 = 20. The global one forces the whole of both sequences into the alignment and is negative. Passing `:matrix *blosum62*` to `alignment-string` (not `align`) adds a `+` to the match line for pairs with a positive score that are not identical, which is useful for spotting conservative substitutions. The scores the aligner uses are those of the matrix given to `align`, and for protein it defaults to BLOSUM62; I passed the matrix to `alignment-string` only for the middle line.

### Semi-global alignment: placing a short sequence

A read or a primer is typically a short sequence to be placed inside a long one, with no penalty for the unaligned ends of the long one. That is what `:semiglobal` does:

```lisp
(show (align "ACGTACGTTTGACCA" "TTTGAC" :mode :semiglobal
             :matrix (nucleotide-matrix 2 -1) :gap-open 3 :gap-extend 1))
(show (align "ACGTACGTTTGACCA" "TTTGAC" :mode :global
             :matrix (nucleotide-matrix 2 -1) :gap-open 3 :gap-extend 1))
```

```text
Score 12, identity 100.0%, 0 gaps

       8 TTTGAC 13
         ||||||
       1 TTTGAC 6

Score -1, identity 40.0%, 9 gaps

       1 ACGTACGTTTGACCA 15
                ||||||  
       1 -------TTTGAC-- 6

```

Semi-global finds the exact placement at position 8 to 13 (score 12, six matches at +2) with no penalty for the overhang; global alignment pays for nine gap characters and scores -1.

### Reading the alignment object

An `alignment` has accessors for everything the report shows:

```lisp
(let ((al (align "ACGTACGT" "ACGACGT" :matrix (nucleotide-matrix 2 -1)
                 :gap-open 3 :gap-extend 1)))
  (list (alignment-aligned-a al) (alignment-aligned-b al)
        (alignment-score al) (alignment-length al) (alignment-gaps al)
        (alignment-identity al) (alignment-midline al)
        (alignment-a-start al) (alignment-a-end al)
        (alignment-b-start al) (alignment-b-end al)))
```

```text
("ACGTACGT" "ACG-ACGT" 11 8 1 0.875 "||| ||||" 0 8 0 7)
```

Seven matches at +2 is 14, one gap of length 1 costs the opening penalty 3, and 14 - 3 = 11. Coordinates are zero-based and half-open like all others, and refer to the original sequences, which makes it easy to go back to features. `align-score` and `percent-identity` return one number when that is all you need:

```lisp
(align-score "ACGT" "ACGT")     ; 20   (four matches at +5)
(align-score "ACGT" "ACCT")     ; 11   (three matches and a mismatch: 15 - 4)
```

Two tests of correctness worth knowing about: the score of a sequence against itself under a matrix is the sum of the diagonal entries for its residues, and the score reported by `align` should equal the score you get by rescoring the alignment yourself. The toolkit's test suite checks both, and so can you: the self-alignment of the 150-residue protein `*p1*` defined below scores 777 (`(align-score *p1* *p1*)`), and the sum of `(score-pair *blosum62* c c)` over its residues is also 777.

### Custom scoring matrices

`make-scoring-matrix` builds a matrix from an alphabet and a list of rows. Transitions (A and G, C and T) are more common than transversions, so a nucleotide matrix that punishes a transition less than a transversion is more realistic:

```lisp
(defvar m (make-scoring-matrix "transition-friendly" "ACGT"
            '((5 -4 -1 -4) (-4 5 -4 -1) (-1 -4 5 -4) (-4 -1 -4 5))))
(score-pair m #\A #\G)                          ; -1
(score-pair m #\A #\C)                          ; -4
(align-score "ACGTAC" "GCGTAC" :matrix m)       ; 24  (one transition)
(align-score "ACGTAC" "CCGTAC" :matrix m)       ; 21  (one transversion)
```

### Worked problem: comparing two diverged copies of a gene

Take the 150-amino-acid gene at positions 94 to 547 of our toy genome (453 bases including the stop codon) and make a diverged copy: a mutation rate of 8 percent per base, then a nine-base deletion at position 200. We compare the two by DNA, by protein, and with different gap penalties.

```lisp
(defvar *gene* (subseq (bioseq-residues *genome*) 94 547))
(rng-seed 99)
(defvar *copy* (mutate-dna *gene* 0.08))
(defvar *copy2* (concatenate 'string (subseq *copy* 0 200) (subseq *copy* 209)))
(list (hamming-distance *gene* *copy*) (edit-distance *gene* *copy*))
```

```text
(33 33)
```

The Hamming distance between the gene and the substitution-only copy is 33 (33 of 453 is 7.3 percent, near the 8 percent expected), and so is the edit distance: with no indels the minimal edit script is just the 33 substitutions. Now align the original with the copy that has the deletion:

```lisp
(defvar *al* (align *gene* *copy2*))
*al*
(list (alignment-score *al*) (alignment-identity *al*) (alignment-gaps *al*) (alignment-length *al*))
```

```text
#<ALIGNMENT GLOBAL score 1914 453 columns 90.9% identity>
(1914 0.9094922737306843 9 453)
```

(The identity is returned as a fraction: 412 identical columns out of 453.) The aligner has put exactly nine gap characters in the shorter sequence. The window around the deletion, columns 185 to 225, shows it:

```lisp
(let ((a (alignment-aligned-a *al*)) (b (alignment-aligned-b *al*)) (mid (alignment-midline *al*)))
  (format t "~A~%~A~%~A~%" (subseq a 185 225) (subseq mid 185 225) (subseq b 185 225)))
```

```text
TGACTTAGGTCAGCAGGCTGAAACTGTAGAACTTCATAGC
||||| ||||||||          ||||||  ||||||||
TGACTCAGGTCAGC---------TTGTAGACGTTCATAGC
```

A run of nine gap characters, in the middle, with a few scattered mismatches on either side. Next, classify the substitutions in the alignment as transitions or transversions, by walking the two aligned strings:

```lisp
(let ((a (alignment-aligned-a *al*)) (b (alignment-aligned-b *al*)) (ts 0) (tv 0))
  (dotimes (i (length a))
    (let ((x (char a i)) (y (char b i)))
      (cond ((or (char= x #\-) (char= y #\-)))
            ((char= x y))
            ((or (and (find x "AG") (find y "AG")) (and (find x "CT") (find y "CT"))) (incf ts))
            (t (incf tv)))))
  (list ts tv))
```

```text
(7 25)
```

Seven transitions and 25 transversions. That is 32 substitutions, one fewer than the 33 mismatches between the originals, because one of the mutated positions lay in the nine deleted bases. In real data transitions outnumber transversions, with a ratio often above 2; here the ratio is 0.28 (a bit over a quarter), because `mutate-dna` replaces a base by one of the three others uniformly, so the expected ratio is 1:2 = 0.5. This is a useful detail: a measured ratio far from 0.5 is evidence that your data did not come from uniform random mutation.

The gap penalties control how the aligner chooses between one long gap and several short ones:

```lisp
(dolist (go '(2 10 30))
  (let ((al (align *gene* *copy2* :gap-open go :gap-extend 1
                                  :matrix (nucleotide-matrix 5 -4))))
    (format t "open ~D  score ~D  gap characters ~D~%" go (alignment-score al) (alignment-gaps al))))
```

```text
open 2  score 1948  gap characters 29
open 10  score 1914  gap characters 9
open 30  score 1894  gap characters 9
```

With a cheap gap-opening cost of 2 the aligner scatters 29 gap characters through the alignment to absorb mismatches; at 10 and above it makes one nine-base gap, which is the true history. If your alignments are full of short gaps, raise the opening penalty.

At the protein level the picture is different. Translate both copies in frame 0 and compare:

```lisp
(defvar *p1* (translate *gene* :table 11))
(defvar *p2* (translate *copy* :table 11))
(list (percent-identity *p1* *p2*) (percent-identity *gene* *copy*))
```

```text
(80.79470198675497 92.71523178807946)
```

At the DNA level the copies are 92.7 percent identical and at the protein level 80.8 percent. Random mutation changes amino acids more often than not (most single-base changes in a codon, especially in the first and second positions, alter the amino acid), so protein identity falls faster than DNA identity. In real genes selection acts on protein function and the opposite pattern appears: synonymous sites (third codon positions) change quickly and protein identity stays high. Comparing the two is the basis of the dN/dS statistic.

Local alignment finds a conserved domain. Take residues 40 to 80 of the first protein and search for them in the second:

```lisp
(defvar *dom* (subseq *p1* 40 80))
(let ((al (align *dom* *p2* :mode :local)))
  (list al (alignment-a-start al) (alignment-a-end al)
        (alignment-b-start al) (alignment-b-end al)))
```

```text
(#<ALIGNMENT LOCAL score 162 40 columns 77.5% identity> 0 40 40 80)
```

The whole 40-residue domain is found at 40 to 80 of the second protein, with a score of 162 and 77.5 percent identity. And a 60-base piece of the gene (a "read") is placed in the diverged copy with semi-global alignment:

```lisp
(let ((al (align (subseq *gene* 100 160) *copy* :mode :semiglobal)))
  (list al (alignment-b-start al) (alignment-b-end al)))
```

```text
(#<ALIGNMENT SEMIGLOBAL score 264 60 columns 93.3% identity> 100 160)
```

It lands at 100 to 160, exactly where it came from, despite the mismatches.

> **Tip**: a full alignment needs memory proportional to the product of the two lengths (one byte per cell for the traceback), so two 100 kb sequences would need 10 GB. For long, similar sequences pass `:band n` to compute only a diagonal band of half-width n: `(align *gene* *copy* :band 20)` gave the same score as the full alignment here (1968), at a fraction of the cost. A band is safe whenever you know the true alignment stays within n of the main diagonal, that is, when the total length of indels is small.

## Searching: indexes, motifs and patterns

Aligning two sequences is quadratic; searching a database needs shortcuts. The toolkit provides an exact-match index, a seeded (BLAST-like) search, and three ways of describing a motif.

### Exact search with a suffix array

`build-suffix-index` builds a suffix array (in C, by prefix doubling): all suffixes of the text in sorted order. `suffix-index-search` then finds every occurrence of a pattern by binary search, in time proportional to the pattern length times the logarithm of the text length. `longest-repeat` finds the longest substring that occurs twice. The classic test text is `BANANAMANANA`:

```lisp
(defvar idx (build-suffix-index "BANANAMANANA"))
(suffix-index-search idx "ANA")                  ; (1 3 7 9)
(suffix-index-search idx "MAN")                  ; (6)
(suffix-index-search idx "XYZ")                  ; nil
(multiple-value-list (longest-repeat idx))       ; ("ANANA" (1 7))
```

Positions are zero-based and sorted, and occurrences may overlap: `ANA` is at 1 and 3, inside `ANANA`. Build the index once for a genome and each query is nearly free.

### Seeded search

A suffix array only finds exact matches. `build-kmer-index` indexes every k-mer of a set of subject sequences, and `seeded-search` follows the strategy of BLAST: find exact k-mer seeds shared with the query, group seeds on the same diagonal, extend promising diagonals with a banded Smith-Waterman alignment, and return the hits scoring at least `:min-score`, best first. Here we make two random 600-base subjects, take a 60-base query from the second one, and search with the query itself, a 10-percent-mutated copy of it, and an unrelated random sequence:

```lisp
(rng-seed 3)
(defvar subs (list (make-bioseq (random-dna 600) :id "subjA")
                   (make-bioseq (random-dna 600) :id "subjB")))
(defvar q (subseq (bioseq-residues (second subs)) 200 260))
(defvar kidx (build-kmer-index subs :k 8))
(seeded-search q kidx :min-score 100)
(seeded-search (mutate-dna q 0.1) kidx :min-score 100)
(seeded-search (random-dna 60) kidx :min-score 100)
```

```text
(#<HIT subjB score 300 query 0-60 subject 200-260>)
(#<HIT subjB score 212 query 5-60 subject 205-260>)
NIL
```

The exact copy scores 300 (60 matches at +5) and is placed at subject coordinates 200 to 260; the mutated copy still finds its source (212); the unrelated query finds nothing. The `hit` object has `hit-subject`, `hit-score`, `hit-query-start`, `hit-query-end`, `hit-subject-start`, `hit-subject-end` and `hit-alignment` (whose own coordinates are relative to the flank window that was aligned, not to the whole subject).

> **Gotcha**: the `min-score` must be above the noise. With the default of 30, or even 40, a random 60-base query matches a 1,200-base database locally with a score in the 60s and 70s just by chance (I saw a spurious 72 and a spurious 62 in my first trials with `:min-score 40` and 60), and you get meaningless hits. The right threshold depends on the database size and the scoring matrix: a bigger database means a higher chance score. Here 100 cleanly separates the signal. Real search programs convert scores to E-values; `rank-by-alignment` gives a bit score for that purpose.

`rank-by-alignment` is the protein equivalent: align a query against every protein of a list and rank the subjects by score:

```lisp
(let* ((props (cds-proteins *cds*))
       (ranked (rank-by-alignment (nth 2 props) props)))
  (dolist (r (subseq ranked 0 3))
    (format t "~A  score ~D  identity ~,1F  bits ~,1F~%"
            (first r) (alignment-score (second r)) (alignment-identity (second r)) (third r))))
```

```text
#<PROTEIN ORF0003 200 aa MEVHGHYTLIMVGTRIARYT...>  score 1039  identity 1.0  bits 404.8
#<PROTEIN ORF0001 150 aa MSGRSARDGGDTYSDSPMFG...>  score 35  identity 0.3  bits 18.1
#<PROTEIN ORF0002 92 aa MRMDTSPGFVPIAGIEGFLL...>  score 30  identity 0.3  bits 16.2
```

Searching the third protein of the genome against all of them returns itself first (identity 1.0, 404.8 bits) and then two unrelated proteins at 16 to 18 bits, a gap of nearly 400 bits between a true hit and the background. `rank-by-alignment` returns `(subject alignment bit-score)` lists, best first, with the bit score computed from the BLOSUM62 gapped Karlin-Altschul parameters (lambda 0.267, K 0.041). The shipped example `examples/06-genome-annotation.lisp` does this with a 20-percent-diverged protein and finds its source at 81 percent identity.

### IUPAC motifs

DNA-binding sites and restriction sites are often written with IUPAC ambiguity codes: `R` for A or G, `Y` for C or T, `N` for anything, and so on. `find-iupac-motif` returns the zero-based start positions of a pattern, and with `:both-strands t` pairs of `(position . strand)`:

```lisp
(find-iupac-motif "GAATTC" "TTGAATTCGGAATTCAA")                ; (2 9)       EcoRI
(find-iupac-motif "GGNCC" "AAGGTCCAAGGACCTT")                  ; (2 9)       N matches any base
(find-iupac-motif "RGATCY" "AAAGGATCCAAA")                     ; (3)         R = A or G, Y = C or T
(find-iupac-motif "AAC" "AAGTT" :both-strands t)               ; ((2 . -1))  the site is on the other strand
(find-iupac-motif "GGATCC" "AAGGATCCAAGGATCCTT" :both-strands t)
```

```text
((2 . 1) (10 . 1) (10 . -1) (2 . -1))
```

The last result needs explaining. `GGATCC` (BamHI) is its own reverse complement, a palindrome, so every site matches on both strands, and with `:both-strands t` it is reported twice, once for each strand, at the same position. That is correct behaviour (restriction enzymes cut both strands of a palindromic site), but remember to deduplicate when you count sites. For `AAC` the single hit on the minus strand means that `GTT` occurs on the given plus strand; strand -1 positions are reported in forward-strand coordinates.

### Position weight matrices

A fixed motif is too rigid for most regulatory signals. A **position weight matrix** (PWM) summarises the variation of the bases at each position of a set of aligned sites as log-odds scores against a background (0.25 per base), with a small pseudocount so that no base has zero probability. The *Escherichia coli* -10 promoter box (consensus `TATAAT`) is the standard example; here are six aligned sites:

```lisp
(defvar pw (make-pwm '("TATAAT" "TATGAT" "TATAAT" "TACAAT" "TATAAT" "AATAAT")))
(pwm-consensus pw)                       ; "TATAAT"
(pwm-width pw)                           ; 6
(pwm-max-score pw)                       ; 9.479614010335169
(pwm-score pw "TATAAT")                  ; 9.479614010335169
(pwm-score pw "GGGGGG")                  ; -10.415037499278844
(pwm-scan pw "GGCTATAATGGCCTATGATCC" :threshold 5.0)
(pwm-scan pw "GGCATTATAGCC" :threshold 5.0 :both-strands t)
```

```text
((3 9.479614010335169 1) (13 7.605144892419029 1))
((3 9.479614010335169 -1))
```

The consensus site scores the maximum, 9.48 bits (log base 2). The first scan finds the perfect site at position 3 and a near match, `TATGAT`, at 13 with 7.6; the second scans both strands of a sequence that contains the reverse complement `ATTATA`... of the site, and reports it on strand -1 at position 3. Each hit is `(position score strand)`, best first. The threshold is your choice: a useful rule is to choose a fraction of `pwm-max-score` (here 5.0 is about half).

### Regular expressions on sequences

For patterns with variable spacing, the toolkit has a small regular-expression engine (literals, `.`, character sets, groups, alternation `|`, quantifiers `* + ? {m,n}` and anchors). `regex-find-all` returns `(start end)` pairs for all non-overlapping matches, `regex-search` the first, `regex-match-at` the end of a match at a given position. The bacterial promoter, a -35 box (`TTGACA`), a spacer of 15 to 19 bases and a -10 box (`TATAAT`) is the standard example, and here the spacer length is scaled down to fit a short test:

```lisp
(regex-find-all "TTGACA[ACGT]{3,5}TATAAT" "CCTTGACAGGGTATAATCC")   ; ((2 17))
(regex-find-all "A+C" "AACAACCAAAC")                              ; ((0 3) (3 6) (7 11))
(regex-find-all "(AT|GC){2}" "ATATGCGCAT")                        ; ((0 4) (4 8))
(regex-search "G[AT]C" "AAGACTT")                                 ; (2 5)
```

Regular expressions are the right tool for a pattern with gaps (an ORF-like `ATG(...)*TAA`, a poly-A signal near a tail) and the wrong one for fuzzy matches with mismatches, for which you want a PWM or an alignment.

## Phylogenetics

Once you have homologous sequences you can ask how they are related. The toolkit does distance-based tree building. `sequence-distance` computes the distance between two aligned sequences under one of three models: `:p` (the proportion of differing sites), `:jc69` (Jukes-Cantor, which corrects for multiple substitutions at the same site) and `:k2p` (Kimura's two-parameter model, which distinguishes transitions from transversions). `distance-matrix` computes all pairwise distances (aligning first when lengths differ) and returns a `dmatrix`; `upgma` and `neighbor-joining` build trees from it; `tree-from-sequences` does both steps.

```lisp
(sequence-distance "ACGTACGTAC" "ACGTACGTAT" :model :p)     ; 0.1
(sequence-distance "ACGTACGTAC" "ACGTACGTAT" :model :jc69)  ; 0.1073
(sequence-distance "ACGTACGTAC" "ACGTACGTAT" :model :k2p)   ; 0.1116
```

One difference in ten sites is a distance of 0.1 by proportion, and the corrected models are slightly larger (0.107 and 0.112), because some substitutions are hidden by later ones at the same site; the correction grows rapidly with divergence and is infinite at p = 0.75 for Jukes-Cantor.

We simulate a small family with a known history. An ancestral gene splits into two clades, A and B, each of which diverged by 8 percent from the ancestor; each clade has two members that diverged by a further 3 percent; an outgroup diverged by 30 percent from the ancestor:

```lisp
(rng-seed 5)
(let* ((anc *gene*) (ca (mutate-dna anc 0.08)) (cb (mutate-dna anc 0.08))
       (taxa (list (make-bioseq (mutate-dna ca 0.03) :id "A1")
                   (make-bioseq (mutate-dna ca 0.03) :id "A2")
                   (make-bioseq (mutate-dna cb 0.03) :id "B1")
                   (make-bioseq (mutate-dna cb 0.03) :id "B2")
                   (make-bioseq (mutate-dna anc 0.30) :id "OUT")))
       (d (distance-matrix taxa :model :k2p))
       (nj (neighbor-joining d)) (up (upgma d)))
  (format t "~A~%" (matrix-string (dmatrix-matrix d) 3))
  (format t "NJ:    ~A~%~A~%" (tree-newick nj) (tree-ascii nj))
  (format t "UPGMA: ~A~%~A~%" (tree-newick up) (tree-ascii up)))
```

```text
 0.000 0.057 0.219 0.225 0.540
 0.057 0.000 0.228 0.234 0.533
 0.219 0.228 0.000 0.043 0.496
 0.225 0.234 0.043 0.000 0.498
 0.540 0.533 0.496 0.498 0.000

NJ:    (((A1:0.026964,A2:0.030362):0.104249,OUT:0.403467):0.071879,B1:0.019602,B2:0.02356);
+
├── + (0.071879)
│   ├── + (0.104249)
│   │   ├── A1 (0.026964)
│   │   └── A2 (0.030362)
│   └── OUT (0.403467)
├── B1 (0.019602)
└── B2 (0.02356)
UPGMA: (((A1:0.028663,A2:0.028663):0.084523,(B1:0.021581,B2:0.021581):0.091605):0.145141,OUT:0.258327);
+
├── + (0.145141)
│   ├── + (0.084523)
│   │   ├── A1 (0.028663)
│   │   └── A2 (0.028663)
│   └── + (0.091605)
│       ├── B1 (0.021581)
│       └── B2 (0.021581)
└── OUT (0.258327)
```

The distance matrix already shows the structure: A1 and A2 are 0.057 apart, B1 and B2 are 0.043 apart, A to B about 0.22, and OUT is about 0.5 from everything. Both methods recover the clades `(A1,A2)` and `(B1,B2)`. They differ in what they assume and how they are drawn:

* **UPGMA** assumes a molecular clock (the same rate of change on every lineage) and produces a **rooted, ultrametric** tree in which every leaf is the same distance from the root. Here it puts the root between OUT and the rest. The outgroup branch is 0.258, shorter than the 0.403 that neighbor joining gives it, which is the price of forcing all leaves to be equidistant.
* **Neighbor joining** makes no clock assumption and produces an **unrooted** tree, printed with a trifurcating root (three children at the top). Branch lengths are allowed to differ, and the long branch to OUT (0.403) is faithful to its large divergence. Reading the unrooted tree: `((A1,A2),OUT)` and `B1` and `B2` all meet at the centre, which is consistent with the true history `((A1,A2),(B1,B2),OUT)`, and indeed the Robinson-Foulds distance between the NJ tree and `((A1,A2),(B1,B2),OUT)` is 0.

Trees are `phylo-node` objects. `tree-newick` writes them in Newick, the standard format (a second argument `nil` leaves out the branch lengths), `parse-newick` reads Newick, `tree-ascii` draws one, and:

```lisp
(tree-newick (parse-newick "((A:0.1,B:0.2):0.3,(C:0.4,D:0.5):0.1);") nil)   ; "((A,B),(C,D));"
(robinson-foulds (parse-newick "((A,B),(C,D));") (parse-newick "((A,C),(B,D));"))   ; 2
(robinson-foulds (parse-newick "((A,B),(C,D));") (parse-newick "((B,A),(D,C));"))   ; 0
```

`robinson-foulds` counts the bipartitions of the leaves found in one tree and not the other: two for a topology that differs by swapping B and C, and zero when only the order of children differs. The other tree functions are `tree-leaf-names`, `tree-leaves`, `tree-height`, `tree-total-length`, `tree-find` and `tree-patristic-distances` (the path lengths between leaves, as a `dmatrix`).

> **Note**: distance methods are fast and good for exploring and for large families, but they throw away the site-by-site information that maximum-likelihood and Bayesian methods use. They work best when the alignment is good and the divergence moderate. For publication-quality trees, export the alignment and use a dedicated program through `run-tool`.
