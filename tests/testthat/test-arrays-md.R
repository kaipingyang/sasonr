# Multi-dimensional arrays, DO OVER and sum statements on array elements.

put_lines <- function(code) as.character(sas_log(sas_run(code), echo = FALSE))

test_that("sas_array() holds the elements, dimensions and lower bounds", {
  a <- sas_array(10, 20, 30)
  expect_s3_class(a, "sas_array")
  expect_identical(attr(a, "dims"), 3L)
  expect_identical(attr(a, "lower"), 1L)
  expect_identical(a[1], 10)
  expect_identical(a[2.9], 20)
  expect_identical(a[c(1, 3, 2)], c(10, 30, 20))
  expect_identical(sas_array(10, 20, 30, .lower = 0L)[0], 10)
  # a per-row subscript with scalar elements and a scalar subscript with columns
  expect_identical(a[c(1, 2, 3, 2)], c(10, 20, 30, 20))
  expect_identical(sas_array(c(1, 2), c(11, 12))[c(2, 1)], c(11, 2))
  # row-major, and a lower bound per dimension
  b <- sas_array(c(1, 2), c(3, 4), c(5, 6), c(7, 8), .dim = c(2, 2))
  expect_identical(b[1, 2], c(3, 4))
  expect_identical(b[c(1, 2), c(2, 1)], c(3, 6))
  d <- sas_array(10, 20, 30, 40, .dim = c(2, 2), .lower = c(0L, 2L))
  expect_identical(d[0, 3], 20)
  expect_identical(d[c(-0, 1), c(2, 3)], c(10, 40))
  # character values (a missing one is a blank), and a zero-length row
  ch <- sas_array("a", "bb", NA_character_)
  expect_identical(ch[3], " ")
  expect_identical(a[numeric()], numeric())
  expect_identical(ch[integer()], character())
  # errors: missing, out-of-range, non-whole bounds, wrong number of subscripts
  expect_error(a[0], class = "sasonr_runtime_error")
  expect_error(a[4], class = "sasonr_runtime_error")
  expect_error(a[NA_real_], class = "sasonr_runtime_error")
  expect_error(a[], class = "sasonr_runtime_error")
  expect_error(b[1], class = "sasonr_runtime_error")
  expect_error(b[1, ], class = "sasonr_runtime_error")
  expect_error(b[, 2], class = "sasonr_runtime_error")
  expect_error(a["a"], class = "sasonr_runtime_error")
  expect_error(sas_array(1, 2, .dim = c(2, 2)), class = "sasonr_runtime_error")
  expect_error(sas_array(1, 2, .lower = c(1L, 2L, 3L)), class = "sasonr_runtime_error")
  expect_error(sas_array(1, "a"), class = "sasonr_runtime_error")
})

test_that("a long sas_array() call wraps one element per line", {
  elements <- paste0("long_array_element_name_0", 1:6)
  code <- paste0(
    "data out; array q{6} ",
    paste(elements, collapse = " "),
    "; i = 2; y = q{i}; run;"
  )
  cd <- sas_translate(code)$steps[[1]]$code
  expect_match(cd, "sas_array(\n", fixed = TRUE)
  expect_match(cd, ")[i]", fixed = TRUE)
  expect_false(grepl(
    paste(elements[1:2], collapse = ", "),
    cd,
    fixed = TRUE
  ))
  expect_true(all(nchar(strsplit(cd, "\n", fixed = TRUE)[[1]]) <= 80L))
})

test_that("a multi-dimensional array is row-major; DIM, DIMn, LBOUNDn, HBOUNDn", {
  m <- put_lines(
    "data _null_; array m[2,3] (1 2 3 4 5 6); a = m[1,3]; b = m[2,1]; d1 = dim(m); d2 = dim2(m); d3 = dim(m, 2); h = hbound1(m); put a= b= d1= d2= d3= h=; run;"
  )
  expect_true("a=3 b=4 d1=2 d2=3 d3=3 h=2" %in% m)
  m <- put_lines(
    "data _null_; array q{0:1, 2:3} q1-q4 (1 2 3 4); x = q{1,2}; l = lbound2(q); put x= l=; run;"
  )
  expect_true("x=3 l=2" %in% m)
  expect_error(sas_run("data _null_; array m[2,2]; x = m[3,1]; run;", on_error = "abort"))
})

test_that("DIM, LBOUND and HBOUND are numeric in vectorised and row-wise steps", {
  code <- "data out; array b{0:2} v1 v2 v3; x = dim(b); y = lbound(b); z = hbound(b); run;"
  auto <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_identical(auto$work, rows$work)
  expect_identical(c(auto$work$out$x, auto$work$out$y, auto$work$out$z), c(3, 0, 2))
})

test_that("DO OVER walks an implicitly subscripted array with _I_", {
  r <- sas_run("data out; array v v1-v3; v1 = 1; v2 = 2; v3 = 3; do over v; v = v * 10; end; run;")
  expect_identical(unlist(r$work$out[c("v1", "v2", "v3")], use.names = FALSE), c(10, 20, 30))
  expect_false("_i_" %in% names(r$work$out))
  expect_error(
    sas_run("data out; array v[2] (1 2); do over v; v = 1; end; run;"),
    class = "sasonr_unsupported"
  )
})

test_that("a sum statement on an array element retains it", {
  r <- sas_run("data out; array a[2] a1 a2; do i = 1 to 3; a[1] + i; a[2] + 10; output; end; run;")
  expect_identical(r$work$out$a1, c(1, 3, 6))
  expect_identical(r$work$out$a2, c(10, 20, 30))
  expect_error(
    sas_run("data out; array a[2]; do i = 1 to 2; a[i] + 1; end; run;"),
    class = "sasonr_unsupported"
  )
})

test_that("PUT of array elements: the value, the element's name, all elements; PUT _ALL_", {
  m <- put_lines(
    "data _null_; array a[3] a1-a3 (10 20 30); put a[2]=; i = 3; put a[i]= a[1]=; put a[2]; put a[*]; run;"
  )
  expect_true(all(c("a2=20", "a3=30 a1=10", "20", "10 20 30") %in% m))
  m <- put_lines(
    "data lots; Qty=1; Region='N'; output; run; data _null_; set lots; put _all_; run;"
  )
  expect_true("Qty=1 Region=N _ERROR_=0 _N_=1" %in% m)
  expect_error(sas_run("data _null_; x = 1; put _character_; run;"), class = "sasonr_unsupported")
})

test_that("character array elements of different lengths keep their own lengths", {
  have <- "data have; length a $1 b $20 c $200; input a $ b $ c $ k; datalines;\nx . longer 1\n. mid . 3\n;\n"
  # an indexed DO loop: each element takes the value with its own length
  r <- sas_run(paste0(
    have,
    "data out; set have; array v{*} a b c; do i = 1 to dim(v); if missing(v{i}) then v{i} = 'NA'; end; run;"
  ))
  expect_identical(r$work$out$a, c("x", "N"))
  expect_identical(r$work$out$b, c("NA", "mid"))
  expect_identical(r$work$out$c, c("longer", "NA"))
  # a subscript from the data: the element it selects gives the length
  r <- sas_run(paste0(
    have,
    "data out; set have; array v{3} a b c; v{k} = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'; x = v{1}; run;"
  ))
  expect_identical(r$work$out$a, c("A", ""))
  expect_identical(r$work$out$c, c("longer", "ABCDEFGHIJKLMNOPQRSTUVWXYZ"))
  # a new variable assigned from an element has the longest element's length
  an <- sas_analyze(sas_parse(
    "data _null_; length a $1 b $20 c $200; array v{3} a b c; x = v{1}; y = v{1} || v{2}; run;"
  )$steps[[1]])
  expect_equal(an$info$x$len, 200L)
  expect_equal(an$info$y$len, 400L)
  # $ length applies only to the new elements
  r <- sas_run(
    "data out; length a $1 b $20; array v{3} $ 10 a b n1; do i = 1 to 3; v{i} = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'; end; run;"
  )
  expect_identical(
    c(r$work$out$a, r$work$out$b, r$work$out$n1),
    c("A", "ABCDEFGHIJKLMNOPQRST", "ABCDEFGHIJ")
  )
})

test_that("a subscript that is not a whole number is truncated toward zero", {
  r <- sas_run(paste(
    "data o; array x {3} x1-x3 (1 2 3); array m {2, 3} _temporary_ (11 12 13 21 22 23);",
    "array t {-2:2} _temporary_ (-20 -10 0 10 20);",
    "i = 2.9; a = x{i}; b = m{1.7, i}; c = m{2.2, 1.999}; d = t{-1.5}; e = t{-0.5};",
    "x{3.5} = 30; x{1.5} = 10; run;"
  ))
  o <- r$work$o
  expect_identical(c(o$a, o$b, o$c, o$d, o$e), c(2, 12, 21, -10, 0))
  expect_identical(c(o$x1, o$x2, o$x3), c(10, 2, 30))
  # truncated below the lower bound: out of range
  expect_error(
    sas_run("data o; array t {3} _temporary_ (1 2 3); v = t{0.5}; run;", on_error = "abort")
  )
})
