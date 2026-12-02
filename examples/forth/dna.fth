\ dna.fth -- sequence work in Forth: GC content, reverse complement, codons and motif counting.

CREATE DNA 64 ALLOT   VARIABLE DNA-LEN
: LOAD-DNA ( addr u -- ) DUP DNA-LEN ! DNA SWAP MOVE ;
: DNA$ ( -- addr u ) DNA DNA-LEN @ ;
S" ATGGCGTACGTTAGCCGATAGCTAGGCTA" LOAD-DNA
." sequence:           " DNA$ TYPE CR

\ GC content: count the G and C bases
: GC? ( char -- flag ) DUP [CHAR] G = SWAP [CHAR] C = OR ;
: GC-COUNT ( addr u -- n ) 0 SWAP 0 ?DO OVER I + C@ GC? IF 1+ THEN LOOP NIP ;
: .GC ( -- ) DNA$ GC-COUNT DUP . ." of " DNA-LEN @ . ." bases are G or C = " 100 * DNA-LEN @ / . ." %" CR ;
." GC content:         " .GC

\ Reverse complement, built in PAD
: COMPLEMENT ( char -- char' )
   CASE
      [CHAR] A OF [CHAR] T ENDOF
      [CHAR] T OF [CHAR] A ENDOF
      [CHAR] C OF [CHAR] G ENDOF
      [CHAR] G OF [CHAR] C ENDOF
      DUP
   ENDCASE ;
: REVCOMP ( addr u -- addr' u )
   {: addr u :}  u 0 ?DO  addr I + C@ COMPLEMENT  PAD u + I - 1- C!  LOOP  PAD u ;
." reverse complement: " DNA$ REVCOMP TYPE CR

\ Codons of the reading frame
: .CODONS ( addr u -- ) 3 / 0 ?DO DUP I 3 * + 3 TYPE SPACE LOOP DROP CR ;
." codons:             " DNA$ .CODONS

\ Counting a motif, overlapping occurrences included, with SEARCH
: COUNT-MOTIF ( a u ma mu -- n )
   {: a u ma mu | n :}
   0 TO n
   BEGIN a u ma mu SEARCH WHILE
      n 1+ TO n  1 /STRING TO u TO a
   REPEAT 2DROP n ;
." occurrences of TA:  " DNA$ S" TA" COUNT-MOTIF . CR
." occurrences of GC:  " DNA$ S" GC" COUNT-MOTIF . CR

\ A table of base counts with a defining word
: COUNTER ( "name" -- ) CREATE 0 , DOES> ( -- addr ) ;
COUNTER #A  COUNTER #C  COUNTER #G  COUNTER #T
: TALLY ( char -- )
   CASE [CHAR] A OF 1 #A +! ENDOF [CHAR] C OF 1 #C +! ENDOF [CHAR] G OF 1 #G +! ENDOF [CHAR] T OF 1 #T +! ENDOF DROP ENDCASE ;
: TALLY-ALL ( addr u -- ) 0 ?DO DUP I + C@ TALLY LOOP DROP ;
DNA$ TALLY-ALL
." base counts:        A=" #A @ . ." C=" #C @ . ." G=" #G @ . ." T=" #T @ . CR
