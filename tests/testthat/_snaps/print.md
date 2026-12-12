# a procedure result prints the log, the listing and the output data sets by default

    Code
      print(m)
    Output
      
      -- Log --
      
      No ERRORs or WARNINGs
      
      -- Listing --
      
      The MEANS Procedure
      
         Analysis Variable : aval
      
               N
      arm    Obs    N            Mean
      -------------------------------
      A        2    2       1.5000000
      
      B        1    1       3.0000000
      -------------------------------
      
      -- Output data sets --
      
      STATS: 3 obs, 4 vars

# a result of sas_run() prints the log, the listing and the WORK data sets by default

    Code
      print(r)
    Output
      
      -- Log --
      
      1          data a;
      2            x = 1;
      3          run;
      
      4          proc means data=a n mean;
      5            var x;
      6          run;
      
      -- Listing --
      
      The MEANS Procedure
      
      Analysis Variable : x
      
      N            Mean
      -----------------
      1       1.0000000
      -----------------
      
      -- WORK data sets --
      
      WORK.A: 1 obs, 1 vars
      
      -- Translation --
      
      DATA step (line 1): L1 vectorised
      PROC MEANS (line 4)

