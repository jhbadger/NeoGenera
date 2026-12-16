# Bioinformatics

*NeoGenera ships a bioinformatics toolkit: sequence objects, parsers for the common file formats, global and local alignment with affine gap penalties, suffix-array and seed-based search, motif tools, phylogenetics, genomic interval arithmetic and a few complete workflows. It is a Lisp library with two C kernels behind it, and it shares the statistics and data frames of the rest of the system. In this chapter you will build up a small genome from scratch, find its genes, work out its codon usage and CpG islands, align diverged copies of a gene, search for motifs, infer a tree, and read the file formats that real data arrives in. Every example uses short inline sequences or sequences generated on the spot, so you can type the code and get the same output.*

Statistics and data frames (`make-dframe`, `df-summarize`, `t-test`, `mann-whitney`) are covered in the Data Analysis chapter; here we use them without re-teaching them. The toolkit lives in the `COMMON-LISP` package, so nothing needs to be imported, and `(doc 'name)` shows the docstring of any function mentioned here.

## What is in the toolkit

| Area | Main functions | Source file |
|---|---|---|
| Sequences | `make-bioseq`, `reverse-complement`, `translate`, `gc-content`, `kmers`, `find-orfs` | `lisp/bio/00-seq.lisp` |
| File formats | `read-fasta`, `read-fastq`, `read-genbank`, `read-gff`, `read-bed`, `read-vcf`, `read-sam`, `read-bam` | `10-formats.lisp` |
| Alignment and search | `align`, `build-suffix-index`, `build-kmer-index`, `seeded-search`, `find-iupac-motif`, `make-pwm`, `regex-find-all` | `20-align.lisp` |
| Phylogenetics and intervals | `distance-matrix`, `upgma`, `neighbor-joining`, `parse-newick`, `merge-intervals`, `make-interval-tree` | `30-phylo.lisp` |
| External programs | `run-tool`, `run-blast`, `run-minimap2`, `samtools-depth` | `40-external.lisp` |
| Viewers | `show-sequence`, `show-alignment`, `show-tree`, `show-features` | `50-present.lisp` |
| Workflows | `annotate-orfs`, `genome-report`, `variant-summary`, `fastq-qc`, `design-primers`, `enrichment` | `60-workflows.lisp` |

Two kernels are written in C because the virtual machine was too slow for them: the dynamic-programming fill of the aligner (`%dp-align`, a Gotoh three-state matrix) and the suffix-array construction (`%suffix-array`, prefix doubling). Everything else, including the traceback, is Lisp.

Two conventions run through the whole toolkit and will save you from off-by-one errors. **Coordinates in objects are zero-based and half-open** (a feature at 0..24 covers the first 24 bases), whatever the file format used; the parsers convert on the way in. And most functions accept **either a `bioseq` or a plain string**, so you can try an idea on a literal before you load a file.

## Sequence objects

A `bioseq` holds an identifier, a description, an alphabet, upper-case residues and, for reads, Phred qualities. The alphabet (`:dna`, `:rna` or `:protein`) is detected from the residues unless you give it.

```lisp
(defvar s (make-bioseq "ATGGCCATTGTAATGGGCCGCTGAAAGGGTGCCCGATAG" :id "demo"))
s
(bioseq-residues s)
(bioseq-alphabet s)
(seq-length s)
(seq-subseq s 3 12)
(make-bioseq "AUGGCC")
(make-bioseq "MKVLA")
```

```text
#<DNA demo 39 bp ATGGCCATTGTAATGGGCCG...>
"ATGGCCATTGTAATGGGCCGCTGAAAGGGTGCCCGATAG"
:DNA
39
#<DNA demo 9 bp GCCATTGTA>
#<RNA 6 bp AUGGCC>
#<PROTEIN 5 aa MKVLA>
```

The printed form shows the alphabet, the id, the length and the first twenty residues. Because the residues are upper-cased on creation, `"atgg"` and `"ATGG"` are the same sequence. Detection is by content: if every letter is one of the nucleotide codes (`ACGT`, `N` and the IUPAC ambiguity codes `RYSWKMBDHV`, with gap characters) the sequence is DNA; if it contains `U`, no `T`, and otherwise only nucleotide codes it is RNA; anything else is protein. That rule has a consequence: a short protein whose letters all happen to be nucleotide or ambiguity codes (`GAS`, `SKMD`) is taken for DNA, so give `:alphabet :protein` explicitly whenever it matters.

### Complement, transcription and reverse complement

```lisp
(complement-seq "ATGC")                   ; "TACG"
(reverse-complement "ATGCNRY")            ; "RYNGCAT"
(reverse-complement s)                    ; #<DNA demo 39 bp CTATCGGGCACCCTTTCAGC...>
(transcribe s)                            ; #<RNA demo 39 bp AUGGCCAUUGUAAUGGGCCG...>
(reverse-transcribe (transcribe "ATGC"))  ; "ATGC"
```

The last two rows of the first example show that IUPAC ambiguity codes are complemented consistently (`R`, purine A or G, becomes `Y`, pyrimidine C or T), and that a `bioseq` in gives a `bioseq` out while a string gives a string. The reverse complement of a reverse complement is the original, a fact worth turning into a test of your own code:

```lisp
(string= (reverse-complement (reverse-complement "ATGCNRY")) "ATGCNRY")   ; T
```

### Composition: GC content, skew and windows

```lisp
(base-counts s)       ; ((#\A . 9) (#\C . 8) (#\G . 14) (#\T . 8))
(gc-content s)        ; 0.5641025641025641
(gc-skew s)           ; 0.2727272727272727
(gc-windows s 10)     ; ((0 . 0.5) (10 . 0.6) (20 . 0.5))
```

`gc-content` is the fraction of G and C among the unambiguous residues (here 22 of 39). `gc-skew` is (G - C)/(G + C), which in bacterial genomes changes sign at the origin and terminus of replication. `gc-windows` returns `(start . fraction)` pairs for windows of the given size, advancing by the window size or by an optional step. Pass them to `plot-line` for a quick picture; we will do that for CpG islands below.

### Translation and genetic codes

`translate` takes a reading frame (0, 1 or 2) and a genetic code table by NCBI number: 1 (standard), 2 (vertebrate mitochondrial), 4, 5, and 11 (bacterial, archaeal and plastid). With `:to-stop t` translation ends at the first stop codon; an incomplete trailing codon is ignored.

```lisp
(translate s)                    ; #<PROTEIN demo 13 aa MAIVMGR*KGAR*>
(translate s :frame 1)           ; #<PROTEIN demo 12 aa WPL*WAAERVPD>
(translate s :to-stop t)         ; #<PROTEIN demo 7 aa MAIVMGR>
(translate "ATGAAATAG" :table 11)       ; "MK*"
(translate "ATGTGAAAA" :table 4)        ; "MWK"   TGA codes for W in table 4
(translate "ATGATAAGAAGG" :table 1)     ; "MIRR"
(translate "ATGATAAGAAGG" :table 2)     ; "MM**"  ATA is M, AGA and AGG are stops in table 2
(codon-amino "ATG")                     ; #\M
(codon-amino "TGA" 4)                   ; #\W
(codon-amino "NNN")                     ; #\X  ambiguous codons give X
```

The two lines with tables 1 and 2 are the standard demonstration that the genetic code is not quite universal: the same twelve bases are `MIRR` in the nucleus and `MM**` in a vertebrate mitochondrion. If you analyse mitochondrial or bacterial sequences with the wrong table you will see stop codons in the middle of genes; that is the symptom to look for.

### k-mers, distances and protein properties

A k-mer is a substring of length k. `kmers` lists them in order, `kmer-counts` returns a hash table of counts (`:canonical t` merges each k-mer with its reverse complement, the right thing for double-stranded DNA), and `kmer-spectrum` returns an alist sorted by count:

```lisp
(kmers "ACGTAC" 3)                       ; ("ACG" "CGT" "GTA" "TAC")
(kmer-spectrum "ACGTACGTAC" 3)           ; (("ACG" . 2) ("CGT" . 2) ("GTA" . 2) ("TAC" . 2))
(canonical-kmer "TTT")                   ; "AAA"
(hamming-distance "GATTACA" "GACTATA")   ; 2
(edit-distance "kitten" "sitting")       ; 3
```

`hamming-distance` counts mismatches between equal-length sequences; `edit-distance` is the Levenshtein distance, which allows insertions and deletions as well. For proteins there are `protein-mass` (average mass in daltons, residues plus one water), `hydropathy-profile` (Kyte-Doolittle, averaged over a sliding window) and, for oligonucleotides, `melting-temperature`:

```lisp
(protein-mass "MAIVMGR")                              ; 777.01068
(hydropathy-profile "MAIVMGRKGAR" 5)                  ; (2.86 2.4 1.14 -0.54 -1.46 -1.48 -2.3)
(melting-temperature "ATGCATGC")                      ; 24.0   (Wallace rule, under 14 bases)
(melting-temperature "ATGCATGCATGCATGCATGC")          ; 51.78  (basic formula for longer ones)
```

(Numbers in comments are rounded; the machine gives values such as `-0.5400000000000001` and `51.78000000000001`.) The Wallace rule is 2 degrees per A or T plus 4 per G or C, which is why `ATGCATGC` gives 2 x 4 + 4 x 4 = 24.

### Compact storage

A chromosome as a string costs a byte per base. `pack-dna` stores two bits per base (ambiguous bases are kept as exceptions), `pack-iupac` four bits and `pack-protein` five:

```lisp
(defvar p (pack-dna "ACGTACGTNACGT"))
(unpack-seq p)                  ; "ACGTACGTNACGT"
(packed-ref p 8)                ; #\N   the exception is kept
(packed-bytes (pack-dna (random-dna 1000)))   ; 252
```

A thousand bases pack into 252 bytes, about four to one. `packed-ref`, `packed-subseq` and `unpack-seq` read them back. The k-mer index described later does not use the packed form; it is for storage.

> **Tip**: `random-dna` and `mutate-dna` are the toolkit's simulation helpers. `(random-dna 100 :gc 0.4)` gives 100 random bases with an expected GC fraction of 0.4, and `(mutate-dna s 0.05)` returns a copy of `s` in which each base has a 5 percent chance of being replaced by a different one. Both draw from `*rng*`, so `(rng-seed n)` makes an experiment reproducible. We rely on them throughout this chapter.

## A toy genome to work on

Real genomes are large and their annotation is not known in advance; for learning, and for testing your own tools, it is better to have a genome in which you *planted* the answers. We will build one with six genes, three on each strand, separated by AT-rich spacers. To make the codon-usage analysis later worthwhile, the genes use a biased codon vocabulary: 60 percent of the time the generator picks the "preferred" synonymous codon for an amino acid (we define that as the alphabetically first synonym), otherwise a random one.

```lisp
(defparameter *bases* "TCAG")

(defun all-codons ()
  (loop for i below 64
        collect (map 'string (lambda (k) (char *bases* k))
                     (list (floor i 16) (mod (floor i 4) 4) (mod i 4)))))

(defparameter *sense* (remove-if (lambda (c) (char= (codon-amino c) #\*)) (all-codons)))

(defun preferred (aa) (find aa *sense* :key #'codon-amino))

(defun pick-codon ()
  (let ((c (rand-choice *sense*)))
    (if (< (rand-uniform) 0.6) (preferred (codon-amino c)) c)))

(defun make-gene (naa)
  (concatenate 'string "ATG"
               (apply #'concatenate 'string (loop repeat (- naa 1) collect (pick-codon)))
               (rand-choice '("TAA" "TAG" "TGA"))))

(defun make-genome (specs)
  "SPECS is a list of (strand amino-acids). Returns the genome string and the planted truth."
  (let ((pieces nil) (truth nil) (pos 0))
    (dolist (s specs)
      (let ((spacer (random-dna (+ 60 (rand-int 60)) :gc 0.35)))
        (push spacer pieces) (incf pos (length spacer))
        (let* ((g (make-gene (second s)))
               (piece (if (= (first s) 1) g (reverse-complement g))))
          (push (list (first s) pos (+ pos (length piece)) (second s)) truth)
          (push piece pieces) (incf pos (length piece)))))
    (push (random-dna 80 :gc 0.35) pieces)
    (values (apply #'concatenate 'string (reverse pieces)) (reverse truth))))
```

`all-codons` enumerates the 64 codons in the order TCAG, the order in which the genetic code tables are stored. `make-genome` returns two values: the sequence and a list of `(strand start end amino-acids)` records recording exactly where each gene was planted, in forward-strand zero-based half-open coordinates. Now build it with a fixed seed:

```lisp
(defvar *truth*)
(defvar *genome*)
(rng-seed 2024)
(multiple-value-bind (g truth) (make-genome '((1 150) (1 90) (-1 200) (1 60) (-1 120) (-1 75)))
  (setf *genome* (make-bioseq g :id "toy1"
                                :description "synthetic genome with six planted genes")
        *truth* truth))
*genome*
*truth*
```

```text
#<DNA toy1 2687 bp GATGTCGTATGATAGAAAAT...>
((1 94 547 150) (1 628 901 90) (-1 1018 1621 200) (1 1689 1872 60) (-1 1956 2319 120) (-1 2379 2607 75))
```

A genome of 2,687 bases with genes of 150, 90, 200, 60, 120 and 75 amino acids. (The `*truth*` print is shown as `(strand start end amino-acids)`.) Note that the start of the genome, `GATGTCGTATGATAG...`, already contains an `ATG` by accident. Random sequence is full of short open reading frames, and separating real genes from accidental ones is what the next section is about.

> **Gotcha**: do not name a variable `*features*`. It is the standard Common Lisp variable holding the list of implementation features (`:neogenera` among them), and and anything that reads it (a `#+` conditional, for one) will see your value instead. I made this very mistake while writing this chapter: the error message, "The value :NEOGENERA is not of type BIO-FEATURE", is how it announced itself. Use `*cds*`, `*feats*` or anything else.

## Reading and writing files

### FASTA

FASTA is the simplest format: a `>` header line with an identifier and optional description, followed by sequence lines. `read-fasta` takes a path (paths ending in `.gz` or `.bgz` are decompressed with the system `gzip`); `parse-fasta` takes a list of lines, which is handy for tests; `map-fasta` streams a big file one record at a time; `write-fasta` and `fasta-string` write.

```lisp
(defvar fa '(">seq1 first test sequence" "ATGGCCATTG" "TAATGGGCCG" ""
             ">seq2" "GGGTTTAAAC" ";comment" "CCC"))
(defvar seqs (parse-fasta fa))
seqs
(mapcar #'bioseq-description seqs)
(princ (fasta-string seqs :width 8))
```

```text
(#<DNA seq1 20 bp ATGGCCATTGTAATGGGCCG> #<DNA seq2 13 bp GGGTTTAAACCCC>)
("first test sequence" NIL)
>seq1 first test sequence
ATGGCCAT
TGTAATGG
GCCG
>seq2
GGGTTTAA
ACCCC
```

The identifier is the text up to the first space, the description is the rest; blank lines and `;` comment lines are skipped, and sequence lines are joined. A round trip through a file looks like this, and I checked that the sequence survives unchanged:

```lisp
(write-fasta (list *genome*) "/tmp/toy1.fa")
(let ((back (first (read-fasta "/tmp/toy1.fa"))))
  (list back (string= (bioseq-residues back) (bioseq-residues *genome*))))
```

```text
(#<DNA toy1 2687 bp GATGTCGTATGATAGAAAAT...> T)
```

and the file begins with `>toy1 synthetic genome with six planted genes` followed by lines of 60 bases, the default width. For a multi-gigabyte file use `map-fasta`, which calls your function on each record and never holds the whole file in memory.

### FASTQ and read quality

FASTQ carries a quality string with every read. `parse-fastq` (and `read-fastq`) give `bioseq` objects whose `bioseq-quality` is a vector of Phred scores, decoded with the usual offset of 33. A Phred score Q means an error probability of 10^(-Q/10), which `error-probability` computes.

```lisp
(defvar fq (list "@r1 lane1" "ACGTACGTAC" "+" "IIIIIIII#!"
                 "@r2" "GGGGNNNN" "+" "55555!!!"))
(defvar reads (parse-fastq fq))
(bioseq-quality (first reads))              ; #(40 40 40 40 40 40 40 40 2 0)
(mean-quality (first reads))                ; 32.2
(quality-trim (first reads) 20)             ; #<DNA r1 8 bp ACGTACGT>
(error-probability 30)                      ; 0.001
(fastq-qc reads)
```

```text
(:READS 2 :MEAN-LENGTH 9.0 :MEAN-QUALITY 23.444444444444443 :Q30-FRACTION 0.4444444444444444
 :GC 0.5 :N-FRACTION 0.2222222222222222 :DUPLICATE-FRACTION 0.0
 :PER-POSITION-QUALITY #(30.0 30.0 30.0 30.0 30.0 20.0 20.0 20.0 2.0 0.0))
```

`quality-trim` removes bases from the 3' end while their quality is below the threshold: the last two bases of `r1` have Q 2 and Q 0 and are dropped. `fastq-qc` summarises a set of reads: counts, mean length, mean quality, the fraction of bases at Q30 or better, GC, the fraction of `N`, the duplicate fraction and the mean quality at each position. The last is what you would plot to see quality decaying along the read; here it falls from 30 to 0 over ten positions because I made the example tails bad on purpose.

### GenBank

A GenBank record has a header, a feature table and the sequence. The parser reads LOCUS, DEFINITION, ACCESSION, ORGANISM, the FEATURES (with `join` and `complement` locations) and ORIGIN. Here is a record of a few lines with a spliced gene on the plus strand and a gene on the minus strand:

```lisp
(defvar seq "ATGGCCATTGTAGTAAGTATGGGCCGCTGATTAGGGCCCAAATTTCATGGAATTCCCGGG")
(defvar gb
  (list "LOCUS       TOY1                      60 bp    DNA     linear   SYN 01-JAN-2025"
        "DEFINITION  Toy locus with a spliced gene and a minus-strand gene."
        "ACCESSION   TOY001"
        "  ORGANISM  Escherichia toyensis"
        "FEATURES             Location/Qualifiers"
        "     source          1..60"
        "                     /organism=\"Escherichia toyensis\""
        "     gene            1..30"
        "                     /gene=\"spl1\""
        "     CDS             join(1..12,19..30)"
        "                     /gene=\"spl1\""
        "                     /product=\"toy spliced protein\""
        "     CDS             complement(31..48)"
        "                     /gene=\"rev1\""
        "                     /note=\"minus strand"
        "                     gene\""
        "ORIGIN"
        (format nil "        1 ~{~A~^ ~}" (loop for i from 0 below 50 by 10
                                              collect (string-downcase (subseq seq i (+ i 10)))))
        (format nil "       51 ~A" (string-downcase (subseq seq 50)))
        "//"))
(defvar rec (first (parse-genbank gb)))
rec
(gb-record-definition rec)
(gb-record-sequence rec)
(dolist (f (gb-record-features rec))
  (format t "~A  ~S  strand ~S~%" f (bio-feature-intervals f) (bio-feature-strand f)))
```

```text
#<GENBANK TOY1 4 features 60 bp>
"Toy locus with a spliced gene and a minus-strand gene."
#<DNA TOY001 60 bp ATGGCCATTGTAGTAAGTAT...>
#<FEATURE source TOY1:0-60(+)>  ((0 . 60))  strand 1
#<FEATURE gene TOY1:0-30(+) spl1>  ((0 . 30))  strand 1
#<FEATURE CDS TOY1:0-30(+) spl1>  ((0 . 12) (18 . 30))  strand 1
#<FEATURE CDS TOY1:30-48(-) rev1>  ((30 . 48))  strand -1
```

Look at the coordinate conversion: GenBank's one-based, inclusive `1..12` is the zero-based half-open `(0 . 12)`, and `19..30` became `(18 . 30)`. The `join` has produced a feature with two intervals, and `complement` set the strand to -1. Multi-line qualifier values are joined (`/note` is `"minus strand gene"`). The generic accessors are `feature-start`, `feature-end` (outer bounds), `feature-length` (sum of the intervals), `feature-name` (the first of gene, locus_tag, Name, ID) and `feature-qualifier`. The most useful function is `feature-sequence`, which extracts the sequence of a feature from the genome, joining the intervals and reverse-complementing the minus strand:

```lisp
(dolist (f (remove-if-not (lambda (f) (string= (bio-feature-type f) "CDS"))
                          (gb-record-features rec)))
  (let ((d (feature-sequence f (gb-record-sequence rec))))
    (format t "~A: ~A -> ~A  (~D bp)~%" (feature-name f) d (translate d) (feature-length f))))
```

```text
spl1: ATGGCCATTGTAATGGGCCGCTGA -> MAIVMGR*  (24 bp)
rev1: ATGAAATTTGGGCCCTAA -> MKFGP*  (18 bp)
```

For `spl1` the six-base "intron" `GTAAGT` between the exons has been spliced out; for `rev1` the minus-strand gene is read as `ATGAAATTTGGGCCCTAA`, the reverse complement of what the plus strand shows. Both begin with ATG and end with a stop codon, which is the first sanity check you should apply to any annotation.

### GFF3, GTF and BED

GFF3 (and GTF, with `:gtf t`) tables have nine tab-separated columns. The parser keeps source, score and phase as qualifiers named `"source"`, `"score"` and `"phase"`, and the attributes column becomes more qualifiers. A BED file has three to six columns and is already zero-based. Both parsers take lists of lines; in this example the lines are built with a small helper that joins fields with tabs.

```lisp
(defun tabs (&rest fields)
  (with-output-to-string (o)
    (loop for f in fields for first = t then nil
          do (unless first (write-char #\Tab o)) (princ f o))))

(defvar feats
  (parse-gff (list "##gff-version 3"
    (tabs "chr1" "demo" "gene" "101" "400" "." "+" "." "ID=gene1;Name=alpha")
    (tabs "chr1" "demo" "mRNA" "101" "400" "." "+" "." "ID=mrna1;Parent=gene1")
    (tabs "chr1" "demo" "exon" "101" "200" "." "+" "." "ID=exon1;Parent=mrna1")
    (tabs "chr1" "demo" "gene" "601" "900" "." "-" "." "ID=gene2;Name=beta"))))
feats
(bio-feature-intervals (first feats))
(feature-qualifier (first feats) "Name")
(bio-feature-qualifiers (first feats))
(parse-bed (list "track name=x"
                 (tabs "chr1" "100" "200" "peak1" "500" "+")
                 (tabs "chr1" "150" "260" "peak2" "300" "-")))
```

```text
(#<FEATURE gene chr1:100-400(+) alpha> #<FEATURE mRNA chr1:100-400(+) mrna1>
 #<FEATURE exon chr1:100-200(+) exon1> #<FEATURE gene chr1:600-900(-) beta>)
((100 . 400))
"alpha"
(("source" . "demo") ("score" . ".") ("phase" . ".") ("ID" . "gene1") ("Name" . "alpha"))
(#<FEATURE bed chr1:100-200(+) peak1> #<FEATURE bed chr1:150-260(-) peak2>)
```

GFF3's `101..400` (one-based, inclusive) became `100-400`; the BED coordinates were left alone. Because every format ends up as the same `bio-feature` object, code that works on one works on all, which is the point of the common representation.

### VCF

`parse-vcf` returns two values, the records and the sample names. Positions stay one-based as in the file (VCF has no zero-based convention); ALT is a list; INFO is an alist, with `T` for flags.

```lisp
(defvar vcf
  (list "##fileformat=VCFv4.2"
        (tabs "#CHROM" "POS" "ID" "REF" "ALT" "QUAL" "FILTER" "INFO" "FORMAT" "S1" "S2")
        (tabs "chr1" "100" "." "A" "G" "50" "PASS" "DP=30" "GT:DP" "0/1:12" "1/1:18")
        (tabs "chr1" "200" "rs1" "C" "T" "60" "PASS" "DP=22;DB" "GT:DP" "0/0:9" "0|1:13")
        (tabs "chr2" "50" "." "AT" "A" "40" "q10" "DP=5" "GT" "0/1" "./.")
        (tabs "chr2" "75" "." "G" "GTT" "45" "PASS" "." "GT" "1/1" "0/1")
        (tabs "chr2" "99" "." "A" "C" "55" "PASS" "DP=40" "GT" "1/1" "1/1")))
(multiple-value-bind (recs samples) (parse-vcf vcf)
  (list recs samples
        (vcf-genotype (first recs) 0)     ; sample S1, first record
        (vcf-genotype (second recs) 1)    ; the phased call 0|1 of S2
        (vcf-genotype (third recs) 1)     ; ./. is missing
        (vcf-info (second recs) "DB")
        (vcf-info (first recs) "DP")
        (mapcar #'vcf-snp-p recs)
        (variant-summary recs)))
```

```text
(#<VCF chr1:100 A>>G #<VCF chr1:200 C>>T #<VCF chr2:50 AT>>A #<VCF chr2:75 G>>GTT #<VCF chr2:99 A>>C)
("S1" "S2")
(0 1)
(0 1)
(NIL NIL)
T
"30"
(T T NIL NIL T)
(:VARIANTS 5 :SNPS 3 :INSERTIONS 1 :DELETIONS 1 :OTHER 0 :TS-TV 2.0 :PASS 4
 :BY-CHROMOSOME (("chr1" . 2) ("chr2" . 3)))
```

(The `multiple-value-bind` here returns a list; I have laid the elements out one per line.) `vcf-genotype` decodes the `GT` field into a list of allele indices, treating `|` and `/` alike and giving `NIL` for a missing allele. `variant-summary` counts SNPs, insertions and deletions, the transition/transversion ratio (here the two transitions A>G and C>T against one transversion A>C give 2.0; a human genome-wide figure is roughly 2, and a ratio near 0.5 would suggest random errors rather than real variants), the number passing the filter and the variants per chromosome.

### SAM and BAM

SAM records have eleven mandatory fields. `parse-sam` returns the records and the header lines; `read-bam` reads the binary form (decompressing with `gzip -dc`, since BGZF is a series of gzip blocks) and gives the same record type, read-only. CIGAR strings are parsed, and a few helpers use them:

```lisp
(defvar sam
  (list (tabs "@HD" "VN:1.6") (tabs "@SQ" "SN:chr1" "LN:100")
        (tabs "read1" "0" "chr1" "10" "60" "20M" "*" "0" "0"
              "ACGTACGTACGTACGTACGT" "IIIIIIIIIIIIIIIIIIII" "NM:i:0")
        (tabs "read2" "16" "chr1" "15" "50" "5S10M5I5M" "*" "0" "0"
              "ACGTACGTACGTACGTACGTACGTA" "IIIIIIIIIIIIIIIIIIIIIIIII")
        (tabs "read3" "4" "*" "0" "0" "*" "*" "0" "0" "ACGT" "IIII")))
(multiple-value-bind (recs header) (parse-sam sam)
  (list recs (mapcar #'sam-end recs)
        (mapcar #'sam-mapped-p recs) (mapcar #'sam-reverse-p recs)
        (cigar-string (sam-record-cigar (second recs)))
        (pileup-depth (subseq recs 0 2) "chr1" 40)))
```

```text
(#<SAM read1 chr1:10 20M> #<SAM read2 chr1:15 5S10M5I5M> #<SAM read3 *:0 *>)
(29 29 -1)
(T T NIL)
(NIL T NIL)
"5S10M5I5M"
#(0 0 0 0 0 0 0 0 0 1 1 1 1 1 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 0 0 0 0 0 0 0 0 0 0 0)
```

`sam-end` is the zero-based exclusive end on the reference, computed from the CIGAR: `read2` starts at (one-based) 15, and its CIGAR `5S10M5I5M` consumes 10 + 5 = 15 reference bases (soft clips and insertions consume none), so it ends at 29. `sam-mapped-p` and `sam-reverse-p` test the FLAG bits (4 and 16), `sam-tag` reads optional fields, and `pileup-depth` turns records into per-position depth on a named reference of the stated length: read 1 covers positions 9 to 28 and read 2 positions 14 to 28, so the depth is 2 where they overlap.
