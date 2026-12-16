
## Finding genes: open reading frames

An **open reading frame** (ORF) is a stretch of DNA that starts with a start codon and runs in frame to the first stop codon. Long ORFs are usually genes, because in random sequence stop codons turn up about once in 21 codons (three of the 64 codons are stops). `find-orfs` scans the three forward frames and, with `:both-strands t`, the three frames of the reverse complement. It returns `orf` objects sorted by start, each with a zero-based forward-strand start, an exclusive end that *includes* the stop codon, a strand (1 or -1), a frame and the protein.

```lisp
(find-orfs *genome* :min-length 100)
(find-orfs *genome* :min-length 100 :both-strands t)
```

```text
(#<ORF 94..547 + frame 1 150aa>)
(#<ORF 94..547 + frame 1 150aa> #<ORF 1018..1621 - frame 1 200aa> #<ORF 1956..2319 - frame 2 120aa>)
```

The keywords are `:min-length` (in amino acids, default 30), `:table` (the genetic code, default 11, the bacterial one), `:both-strands` (default off) and `:start-codons` (default just `ATG`). Forgetting `:both-strands` is the commonest mistake: the first call above finds only the one gene on the plus strand. With both strands and a threshold of 100 amino acids, the three longest planted genes are found at exactly the planted coordinates: 94..547, 1018..1621 on the minus strand, and 1956..2319 on the minus strand.

For a minus-strand ORF the coordinates are still forward-strand: 1018..1621 is the region you would cut out of the plus strand, and the gene reads right to left, starting at the high coordinate. The protein of an ORF excludes the stop codon, so `orf-length` (the number of amino acids) is `(end - start) / 3 - 1`.

```lisp
(let ((o (first (find-orfs *genome* :min-length 140))))
  (list (orf-start o) (orf-end o) (orf-strand o) (orf-frame o)
        (subseq (orf-protein o) 0 30)
        (translate (subseq (bioseq-residues *genome*) (orf-start o) (orf-end o)) :table 11)))
```

```text
(94 547 1 1 "MSGRSARDGGDTYSDSPMFGNLDMAASDKF" "MSGRSARDGGDTYSDSPMFGNLDMAASDKFIEVARSTSMRIVIKVYKYMSRGCCTLRCYTSSDLGQQAETVELHSPCISVNLASWCRPIRSGLLIETLRPVAPGPSGSLDRFKPQAVTTFKFSPPRARGVAIAVPPRSPAVGELQTRKSR*")
```

(The second string was long; I have shown it in full to make the point: slicing the genome at the ORF's coordinates and translating gives the ORF's protein plus the terminal `*`.) The frame is 1 because 94 mod 3 is 1.

### Sensitivity against false positives

Here is why we planted the genes. We know the truth, so we can count how many planted genes a threshold finds and how many ORFs are spurious. A planted gene counts as found if an ORF ends at the same stop codon on the same strand. (We compare the stop rather than the start, because an in-frame ATG in the spacer upstream of a gene can extend the ORF by a few codons: the 90-amino-acid gene was found as a 92-amino-acid ORF.)

```lisp
(defun truth-hit-p (orf)
  (find-if (lambda (tr) (and (= (first tr) (orf-strand orf))
                             (if (= (first tr) 1)
                                 (= (third tr) (orf-end orf))
                                 (= (second tr) (orf-start orf)))))
           *truth*))

(format t "min-len  ORFs  planted-found  spurious~%")
(dolist (m '(30 50 60 80 100 150))
  (let* ((orfs (find-orfs *genome* :min-length m :both-strands t))
         (hits (count-if #'truth-hit-p orfs)))
    (format t "~7D ~5D ~8D ~11D~%" m (length orfs) hits (- (length orfs) hits))))
```

```text
min-len  ORFs  planted-found  spurious
     30    17        6          11
     50    11        6           5
     60     8        6           2
     80     5        4           1
    100     3        3           0
    150     2        2           0
```

This is the classic trade-off, in one table. At 30 amino acids every planted gene is found but eleven of the seventeen ORFs are noise. At 100 there is no noise but half the genes are missed: the 60, 75 and 90-residue genes are shorter than the threshold. A threshold of 60 recovers all six planted genes at the cost of two false ones. Real annotation pipelines face exactly this and resolve it with more evidence (codon usage, ribosome-binding sites, similarity to known proteins). The next sections build two of those lines of evidence.

> **Note**: a random sequence of the same composition would give ORFs of 20 or so codons on average, with an exponentially decaying tail; the probability that a random ORF exceeds n codons is about (61/64)^n. A 100-codon ORF has a chance of roughly 1 in 120 of arising by accident in a given frame, which is why 100 is a classic bacterial threshold, and why it is so much worse for short genes.

Turning the ORFs into a data frame ties this to the statistics tools. We build a table with the length of each ORF, its GC content and whether it is a planted gene, then ask whether real genes differ:

```lisp
(defvar *orfs* (find-orfs *genome* :min-length 30 :both-strands t))
(defvar *tab*
  (make-dframe '("start" "end" "strand" "aa" "gc" "planted")
    (list (mapcar #'orf-start *orfs*)
          (mapcar #'orf-end *orfs*)
          (mapcar #'orf-strand *orfs*)
          (mapcar #'orf-length *orfs*)
          (mapcar (lambda (o) (gc-content *genome* (orf-start o) (orf-end o))) *orfs*)
          (mapcar (lambda (o) (if (truth-hit-p o) "yes" "no")) *orfs*))))
(df-summarize *tab* '("planted") (list "n" #'length "aa")
                                 (list "mean aa" #'mean "aa")
                                 (list "mean gc" #'mean "gc"))
```

```text
#<DFRAME 2 rows x 4 columns>
planted  n   mean aa mean gc 
     no 11  49.54545 0.41394 
    yes  6 116.16667 0.41721 
```

The planted genes are much longer on average (116 against 50 amino acids) but have almost the same GC content, so GC does not help to tell them apart here; length does. A rank test confirms it:

```lisp
(let ((yes (loop for i below (df-nrow *tab*)
                 when (string= (df-ref *tab* i "planted") "yes") collect (df-ref *tab* i "aa")))
      (no  (loop for i below (df-nrow *tab*)
                 when (string= (df-ref *tab* i "planted") "no") collect (df-ref *tab* i "aa"))))
  (mann-whitney yes no))
```

```text
Wilcoxon rank sum test with continuity correction
data: difference in location
statistic = 63.00000, p-value = 0.00301
alternative hypothesis: two-sided
```

(The table printout and the `table` of strands, `(table *tab* "strand")`, show 9 ORFs on the minus strand and 8 on the plus; `plot-histogram` of the lengths shows the skew of random ORFs toward short ones.) The Data Analysis chapter explains the test; the point here is that a ranking test on ORF length is a defensible way to justify your threshold.

## Annotation: from ORFs to a feature table

`annotate-orfs` wraps `find-orfs` and returns `bio-feature` objects of type `CDS`, with qualifiers `locus_tag` (ORF0001, ORF0002, ...), `translation` and `codon_start`, sorted by position, which is the same representation the parsers use. Everything in the file-format section therefore applies to them.

```lisp
(defvar *cds* (annotate-orfs *genome* :min-length 55))
(dolist (f *cds*)
  (format t "~A  ~A aa~%" f (length (feature-qualifier f "translation"))))
```

```text
#<FEATURE CDS toy1:94-547(+) ORF0001>  150 aa
#<FEATURE CDS toy1:622-901(+) ORF0002>  92 aa
#<FEATURE CDS toy1:1018-1621(-) ORF0003>  200 aa
#<FEATURE CDS toy1:1603-1858(+) ORF0004>  84 aa
#<FEATURE CDS toy1:1689-1872(+) ORF0005>  60 aa
#<FEATURE CDS toy1:1844-2015(-) ORF0006>  56 aa
#<FEATURE CDS toy1:1890-2094(+) ORF0007>  67 aa
#<FEATURE CDS toy1:1956-2319(-) ORF0008>  120 aa
#<FEATURE CDS toy1:2045-2222(-) ORF0009>  58 aa
#<FEATURE CDS toy1:2379-2607(-) ORF0010>  75 aa
```

Ten features, six of them the planted genes (ORF0001, 0002, 0003, 0005, 0008 and 0010) and four of them noise. Look at ORF0004 (1603-1858) and ORF0005 (1689-1872): they overlap by 169 bases, but in different reading frames. The real gene is ORF0005; ORF0004 is a "shadow" ORF, an accidental open frame that happens to lie across it. Such shadows are an unavoidable by-product of scanning all six frames. Likewise ORF0006 on the minus strand lies across ORF0005 on the plus strand. Genes do overlap in real genomes, but rarely; a genome annotator would flag all three of these overlaps, and keep the one with the better codon usage.

A good check of any annotation is that the DNA of every feature, extracted with `feature-sequence`, begins with a start codon, ends with a stop and translates to the stored protein. Check a minus-strand feature:

```lisp
(let* ((f (first (remove-if-not (lambda (f) (= (bio-feature-strand f) -1)) *cds*)))
       (dna (feature-sequence f *genome*)))
  (list (subseq dna 0 3) (subseq dna (- (length dna) 3))
        (string= (translate dna :table 11)
                 (format nil "~A*" (feature-qualifier f "translation")))))
```

```text
("ATG" "TAA" T)
```

`feature-sequence` reverse-complemented the minus-strand region, the start codon is `ATG`, the stop is `TAA`, and the translation matches the stored protein plus the stop. `genome-report` summarises the whole thing:

```lisp
(genome-report *genome* :min-length 55)
```

```text
(:LENGTH 2687 :GC 0.4082620022329736 :GC-SKEW 0.028258887876025523 :ORFS 10
 :FORWARD 5 :REVERSE 5 :CODING-FRACTION 0.8414588760699665 :LONGEST-ORF 603)
```

A 2.7 kb genome with 41 percent GC, ten ORFs, five on each strand, and 84 percent of the sequence covered by some ORF (real bacterial genomes are about 88 percent coding, but ours is inflated by the overlapping spurious ORFs). `:longest-orf` is in bases, 603 = 201 codons with the stop. The same workflow is the shipped example `examples/06-genome-annotation.lisp`, which builds a 16 kb synthetic genome with 30 planted genes, annotates it, searches a diverged protein against the proteome and builds a tree.

### Intervals: intergenic regions, coverage and overlap queries

Genomic questions are usually questions about intervals. The toolkit's interval functions work on `(start . end)` pairs, half-open and zero-based like everything else. We take the three confident genes (min-length 100) and ask for the intergenic regions:

```lisp
(defvar *genes* (annotate-orfs *genome* :min-length 100))
(defvar *ivs* (mapcar (lambda (f) (cons (feature-start f) (feature-end f))) *genes*))
*ivs*
(interval-complement *ivs* (seq-length *genome*))
(coverage-segments (coverage-depth *ivs* (seq-length *genome*)))
```

```text
((94 . 547) (1018 . 1621) (1956 . 2319))
((0 . 94) (547 . 1018) (1621 . 1956) (2319 . 2687))
((0 94 0) (94 547 1) (547 1018 0) (1018 1621 1) (1621 1956 0) (1956 2319 1) (2319 2687 0))
```

`interval-complement` gives the gaps, within the genome length. `coverage-depth` is a vector of how many intervals cover each position (a difference array under the hood, so it is fast), and `coverage-segments` run-length-encodes it as `(start end depth)`. With three non-overlapping genes depth is 0 or 1; if genes overlapped, 2 would appear, which is exactly how you find overlaps. The other functions are `merge-intervals` (merge overlapping or touching pairs), `intersect-intervals`, and, for queries, `make-interval-tree` and `build-feature-index`:

```lisp
(merge-intervals '((1 . 5) (4 . 9) (20 . 25) (9 . 12)))       ; ((1 . 12) (20 . 25))
(intersect-intervals '((0 . 10) (20 . 30)) '((5 . 25)))       ; ((5 . 10) (20 . 25))

(defvar *idx* (build-feature-index *genes*))
(features-overlapping *idx* "toy1" 1000 1100)   ; (#<FEATURE CDS toy1:1018-1621(-) ORF0002>)
(nearest-feature *genes* "toy1" 1700)           ; the same feature, and the distance 80
```

`build-feature-index` makes one interval tree per sequence id; an overlap query takes O(log n + k) time, so you can annotate a million variants against a million genes. Notice that `merge-intervals` merges *touching* intervals (4 to 9 and 9 to 12) as well as overlapping ones.

With the intergenic intervals in hand, we can compare composition. Coding regions have a higher GC than spacers in this toy genome, as in many bacteria:

```lisp
(flet ((gc-of (ivs)
         (gc-content (apply #'concatenate 'string
                            (mapcar (lambda (iv) (subseq (bioseq-residues *genome*) (car iv) (cdr iv))) ivs)))))
  (list (gc-of *ivs*) (gc-of (interval-complement *ivs* (seq-length *genome*)))))
```

which gives `0.426` for the genes and `0.389` for the intergenic regions, a small difference here because the planted codon bias is not a GC bias and the spacers were generated with a GC of 0.35.

## Codon usage

The genetic code is redundant: leucine has six codons, arginine six, serine six, and so on. Organisms do not use synonymous codons equally, and genes that are expressed highly tend to use a narrower vocabulary. **Codon usage** is the table of how often each codon appears in the coding sequences. There is no `codon-usage` function in the toolkit, but it takes a dozen lines to write with what is there, and it makes a good template for writing your own analyses.

```lisp
(defun codons-of (dna)
  (loop for i from 0 to (- (length dna) 3) by 3 collect (subseq dna i (+ i 3))))

(defun codon-usage (cds-dna-list)
  (let ((h (make-hash-table :test 'equal)))
    (dolist (dna cds-dna-list)
      (dolist (c (butlast (codons-of dna)))        ; drop the stop codon
        (incf (gethash c h 0))))
    h))

(defvar *usage*
  (codon-usage (mapcar (lambda (f) (feature-sequence f *genome*)) *genes*)))

(loop for v being the hash-values of *usage* sum v)       ; 470
```

470 codons: the three genes have 150 + 200 + 120 = 470 sense codons plus their stops. The standard way to compare synonymous codons is **relative synonymous codon usage** (RSCU): the observed count of a codon divided by the count expected if all synonymous codons were used equally. An RSCU of 1 means no bias; a value of 4.8 for arginine's CGT means it is used nearly five times as often as an even split would give. We put the table in a data frame, with the counts and RSCU, ordered by amino acid:

```lisp
(defvar *rows*
  (sort (loop for c in (all-codons)
              unless (char= (codon-amino c) #\*)
                collect (list c (codon-amino c) (gethash c *usage* 0)))
        #'char< :key #'second))

(defun rscu (aa count)
  (let* ((syn (remove aa *sense* :key #'codon-amino :test-not #'char=))
         (total (loop for c in syn sum (gethash c *usage* 0))))
    (if (zerop total) 0.0 (/ count (/ (float total) (length syn))))))

(defvar *cu*
  (make-dframe '("codon" "aa" "count" "rscu")
    (list (mapcar #'first *rows*)
          (mapcar (lambda (r) (string (second r))) *rows*)
          (mapcar #'third *rows*)
          (mapcar (lambda (r) (rscu (second r) (third r))) *rows*))))

(df-head (df-sort *cu* "rscu" :descending t) 8)
```

```text
#<DFRAME 8 rows x 4 columns>
codon aa count    rscu 
  CGT  R    46 4.84211 
  TCT  S    35 4.11765 
  TTA  L    26 3.71429 
  ACT  T    22 3.14286 
  GTT  V    20 3.07692 
  GCT  A    21 2.70968 
  CCT  P    23 2.62857 
  GGT  G    21 2.62500 
```

The eight codons with the highest RSCU are exactly the "preferred" codons we built in. The engine of the toy genome was that the alphabetically first synonym is chosen 60 percent of the time, and the table recovers it: the preferred codon of each amino acid has a mean RSCU of 2.27, and all the others 0.38.

```lisp
(mean (loop for r in *rows* when (string= (first r) (preferred (second r)))
            collect (rscu (second r) (third r))))     ; 2.27
(mean (loop for r in *rows* unless (string= (first r) (preferred (second r)))
            collect (rscu (second r) (third r))))     ; 0.38
```

For leucine the six codons were used `TTA 26, TTG 5, CTT 2, CTC 2, CTA 3, CTG 4` times, and a goodness-of-fit test against uniform usage rejects equality overwhelmingly:

```lisp
(chisq-gof '(26 5 2 2 3 4))
```

```text
Chi-squared test for given probabilities
data: observed vs expected
statistic = 62.85714, df = 5, p-value = 3.116e-12
```

Why is this useful? In real work, codon usage is one of the strongest signals for gene finding: a candidate ORF whose codon usage matches the genome's table is more likely a real gene than one whose usage looks like the background. The comparison is a one-line extension: compute the log-likelihood of a candidate under the genome's usage table, and compare it with the same quantity under uniform usage (Exercise 3).

## CpG islands

In vertebrate genomes the dinucleotide CpG (a C followed by a G on the same strand) is depleted: cytosines in CpG are often methylated, and methylated cytosine mutates to thymine. Short stretches of a few hundred bases that escape this, typically near gene promoters, keep the expected number of CpGs and are called **CpG islands**. The classic definition (Gardiner-Garden and Frommer) is a region of at least 200 bases with a GC content above 50 percent and an observed-to-expected CpG ratio above 0.6, where

observed/expected = (number of CG dinucleotides) x length / (number of C x number of G).

First the two helper functions and a test region: 600 bases of CpG-depleted, AT-rich background, a 400-base island rich in `CG`, and 600 more bases of background. The depletion is imitated by turning every `CG` of random sequence into `TG`, as methylation-driven deamination would.

```lisp
(defun count-dinuc (s d)
  (let ((n 0))
    (loop for i from 0 below (1- (length s))
          when (and (char= (char s i) (char d 0)) (char= (char s (1+ i)) (char d 1)))
            do (incf n))
    n))

(defun cpg-oe (s)
  (let ((c (count #\C s)) (g (count #\G s)) (cg (count-dinuc s "CG")))
    (if (or (zerop c) (zerop g)) 0.0 (/ (* cg (length s)) (float (* c g))))))

(defun deplete-cpg (s)
  (let ((o (copy-seq s)))
    (loop for i from 0 below (1- (length o))
          when (and (char= (char o i) #\C) (char= (char o (1+ i)) #\G))
            do (setf (char o i) #\T))
    o))

(defun island (n)
  (apply #'concatenate 'string
         (loop repeat (floor n 2)
               collect (rand-choice '("CG" "CG" "GC" "GG" "CC" "CA" "TG" "AC" "CG" "GA")))))

(rng-seed 31)
(defvar *region*
  (concatenate 'string (deplete-cpg (random-dna 600 :gc 0.40))
                       (island 400)
                       (deplete-cpg (random-dna 600 :gc 0.40))))

(format t "whole: length ~D  GC ~,3F  CpG o/e ~,2F~%" (length *region*)
        (gc-content *region*) (cpg-oe *region*))
(format t "background: GC ~,3F o/e ~,2F; island: GC ~,3F o/e ~,2F~%"
        (gc-content *region* 0 600) (cpg-oe (subseq *region* 0 600))
        (gc-content *region* 600 1000) (cpg-oe (subseq *region* 600 1000)))
```

```text
whole: length 1600  GC 0.464  CpG o/e 0.87
background: GC 0.372 o/e 0.00
island: GC 0.767 o/e 1.26
```

The whole region has an observed-to-expected CpG ratio of 0.87, which hides the structure; the background has none at all (0.00) and the island more than expected (1.26). A single number over the whole region cannot find an island, so we slide a window along it, keep the windows that pass both criteria, merge overlapping windows with `merge-intervals`, and discard merged regions shorter than the minimum length:

```lisp
(defun cpg-islands (s &key (window 100) (step 10) (min-gc 0.5) (min-oe 0.6) (min-length 200))
  (let ((hits nil))
    (loop for i from 0 to (- (length s) window) by step
          do (let ((w (subseq s i (+ i window))))
               (when (and (> (gc-content w) min-gc) (> (cpg-oe w) min-oe))
                 (push (cons i (+ i window)) hits))))
    (remove-if (lambda (iv) (< (- (cdr iv) (car iv)) min-length))
               (merge-intervals hits))))

(cpg-islands *region*)
```

```text
((530 . 1070))
```

One island, from 530 to 1070 (540 bases), around the planted one at 600 to 1000. The edges are blurred by about one window width on each side, because a 100-base window that is half island and half background can still pass both tests; smaller windows sharpen the boundary at the cost of more noise. The island passes the classic criteria:

```lisp
(let ((iv (first (cpg-islands *region*))))
  (list (- (cdr iv) (car iv)) (gc-content *region* (car iv) (cdr iv))
        (cpg-oe (subseq *region* (car iv) (cdr iv)))))      ; (540 0.687 1.16)
```

The GC profile gives the same picture. `gc-windows` returns `(start . fraction)` pairs, and `plot-line` draws them:

```lisp
(let ((w (gc-windows *region* 50 25)))
  (format t "~A~%" (plot-line (mapcar #'car w) (mapcar #'cdr w)
                              :width 50 :height 8 :title "GC fraction")))
```

```text
     GC fraction
0.84|⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⡠⠢⡀⠀⡀⠀⢠⠚⡄⠀⠀⢀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀
    |⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⡇⠀⠘⠉⠈⠉⠁⠀⠱⡠⠒⠹⡀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀
    |⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⢰⠁⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⡇⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀
    |⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⡸⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⢣⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀
    |⠀⠀⠀⠀⠀⠀⢀⠀⠀⠀⠀⢀⢧⠀⢀⢦⠀⢰⠁⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠘⣤⣀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⢀⣀
    |⡀⠀⠀⡎⢣⠀⡞⡄⠀⡠⡀⡸⠀⡇⡜⠀⠋⠁⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠁⠀⠑⠢⡀⠀⠀⢀⢆⠀⠀⠀⢠⠲⡀⠀⢸⠀
    |⠘⣄⠼⠀⠘⡼⠀⠑⠊⠀⠱⠃⠀⢸⠃⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠈⠉⠢⠊⠘⢄⠎⢆⡎⠀⢣⠀⡇⠀
0.20|⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠈⡶⠁⠀
    +--------------------------------------------------
     0                                             1550
```

The plateau between roughly 600 and 1000 is the island. Real CpG island finders add refinements (Takai-Jones criteria, hidden Markov models), but this is the functional core, built from `gc-content`, a dinucleotide count and `merge-intervals`.
