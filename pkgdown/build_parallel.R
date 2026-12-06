# Build the pkgdown site with the slow, independent parts in parallel: the
# home page, the articles and the reference topics are dealt round-robin to
# `cores` separate R processes (callr, each with its own temporary directory);
# the indexes, news, sitemap and redirects follow, then the LLM docs and the
# search index side by side.  Same pages as pkgdown::build_site().
#
# Rscript pkgdown/build_parallel.R SITE_SRC DEST [CORES]
a <- commandArgs(TRUE)
src <- normalizePath(a[1])
dst <- a[2]
cores <- if (length(a) >= 3) as.integer(a[3]) else 4L
suppressPackageStartupMessages(library(pkgdown))
ov <- list(destination = dst)
t0 <- proc.time()[["elapsed"]]
stamp <- function(label) {
  cat(sprintf("[%6.1f s] %s\n", proc.time()[["elapsed"]] - t0, label))
}
pkg <- as_pkgdown(src, override = ov)
init_site(pkg, ov)
stamp("init_site")

items <- c(
  list(list(kind = "home")),
  lapply(pkg$vignettes$name, function(x) list(kind = "article", name = x)),
  lapply(pkg$topics$name, function(x) list(kind = "topic", name = x))
)
# The articles share one source directory (pkgdown copies their images through
# fixed temporary names there), so one process renders all of them; the home
# page and the reference topics are dealt to the other processes.
is_article <- vapply(items, function(x) x$kind == "article", TRUE)
others <- items[!is_article]
chunks <- c(
  list(items[is_article]),
  split(others, (seq_along(others) - 1L) %% max(cores - 1L, 1L))
)

worker <- function(src, ov, ch) {
  library(pkgdown)
  pkg <- as_pkgdown(src, override = ov)
  for (it in ch) {
    if (it$kind == "home") {
      build_home(pkg, override = ov, preview = FALSE)
    } else if (it$kind == "article") {
      build_article(it$name, pkg, new_process = TRUE, override = ov)
    }
  }
  tp <- vapply(Filter(function(x) x$kind == "topic", ch), `[[`, "", "name")
  if (length(tp)) {
    build_reference(pkg, lazy = FALSE, override = ov, preview = FALSE, devel = FALSE, topics = tp)
  }
  "ok"
}
bg <- function(fun, args, k) {
  td <- file.path(tempdir(), paste0("w", k))
  dir.create(td, showWarnings = FALSE)
  callr::r_bg(
    fun,
    args,
    env = c(callr::rcmd_safe_env(), TMPDIR = td),
    stdout = file.path(td, "out.log"),
    stderr = "2>&1"
  )
}
wait_all <- function(ps, what) {
  for (p in ps) {
    p$wait()
  }
  bad <- vapply(ps, function(p) p$get_exit_status() != 0L, NA)
  if (any(bad)) {
    for (p in ps[bad]) {
      print(tryCatch(p$get_result(), error = function(e) e))
    }
    stop(what, " failed")
  }
}
ps <- lapply(seq_along(chunks), function(k) bg(worker, list(src, ov, chunks[[k]]), k))
wait_all(ps, "a worker")
stamp("home, articles, reference topics")

build_reference_index(pkg)
build_articles_index(pkg)
build_tutorials(pkg, override = ov, preview = FALSE)
build_news(pkg, override = ov, preview = FALSE)
pkgdown:::build_sitemap(pkg)
build_redirects(pkg, override = ov)
stamp("indexes, news, sitemap, redirects")

# the LLM docs and the search index read the finished pages and write
# different files
ps <- list(
  bg(
    function(src, ov) {
      pkg <- pkgdown::as_pkgdown(src, override = ov)
      pkgdown::build_llm_docs(pkg)
    },
    list(src, ov),
    "llm"
  ),
  bg(
    function(src, ov) {
      pkg <- pkgdown::as_pkgdown(src, override = ov)
      pkgdown::build_search(pkg, override = ov)
    },
    list(src, ov),
    "search"
  )
)
wait_all(ps, "llm docs or search")
stamp("llm docs and search")
pkgdown:::check_built_site(pkg)
stamp("done")
