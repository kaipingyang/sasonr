# PROC SQL row order rules: the order of rows of equal sort keys, merge and
# hash joins, nested loops, remerged groups, and summary functions of zero
# rows.  The expected rows are fixed.

q4_data <- "
data n1; input x t1 $; datalines;
4 a1
1 a2
7 a3
4 a4
. a5
9 a6
;
data n2; input y t2 $; datalines;
5 b1
4 b2
8 b3
2 b4
4 b5
. b6
;
data p; input k v $ idp; datalines;
2 a 1
1 b 2
2 a 3
3 c 4
1 b 5
2 b 6
4 d 7
;
data q; input k v $ idq; datalines;
1 b 1
2 a 2
2 b 3
1 b 4
5 e 5
2 a 6
;
run;
"
