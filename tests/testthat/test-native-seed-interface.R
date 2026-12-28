# Small deterministic inputs from the reviewed native seed campaign.
# Repetition comparisons are within one process, not cross-platform oracles.
native_seed_inputs <- function(code) {
  fixtures <- normalizePath(test_path("fixtures", "native-seed"))
  root <- tempfile("lea-native-seed-")
  dir.create(root)
  old <- getwd()
  had_rng <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_rng) old_rng <- get(".Random.seed", envir = .GlobalEnv)
  on.exit({
    setwd(old)
    unlink(root, recursive = TRUE)
    if (had_rng) {
      assign(".Random.seed", old_rng, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  for (name in c("tiny.geno", "tiny.lfmm", "tiny.env")) {
    stopifnot(file.copy(file.path(fixtures, paste0(name, ".txt")),
                       file.path(root, name)))
  }
  setwd(root)
  code()
}

native_seed_metadata <- function(project, expected = NULL) {
  seeds <- vapply(project@runs, function(run) {
    expect_type(run@seed, "integer")
    expect_length(run@seed, 1L)
    expect_false(anyNA(run@seed))
    run@seed
  }, integer(1))
  if (!is.null(expected)) expect_identical(unname(seeds), expected)
  invisible(seeds)
}

native_seed_snmf_values <- function(project, run) {
  q <- Q(project, K = 2L, run = run)
  g <- G(project, K = 2L, run = run)
  expect_identical(dim(q), c(30L, 2L))
  expect_identical(dim(g), c(144L, 2L))
  expect_true(all(is.finite(q)))
  expect_true(all(is.finite(g)))
  expect_true(all(q >= -1e-8 & q <= 1 + 1e-8))
  expect_true(all(abs(rowSums(q) - 1) <= 1e-5))
  # Historical diploid G: normalize, clip to [a,b], then C %G (six digits).
  # Invert rounding/clipping to test compatibility with a unit-sum precursor.
  # Unclipped triplets retain the original absolute 1e-5 sum criterion.
  a <- 0.0001
  b <- 1 - a
  expect_true(all(g >= a & g <= b))
  e <- 0.5 * 10^(floor(log10(g)) - 5)
  lo <- g - e
  hi <- g + e
  lo[g == a] <- 0
  hi[g == b] <- 1
  fp <- 16 * .Machine$double.eps
  for (k in seq_len(ncol(g))) {
    triplets <- matrix(g[, k], nrow = 3L)
    affected <- colSums(triplets == a | triplets == b) > 0L
    expect_true(all(abs(colSums(triplets)[!affected] - 1) <= 1e-5))
    expect_true(all(colSums(matrix(lo[, k], nrow = 3L))[affected] <= 1 + fp))
    expect_true(all(colSums(matrix(hi[, k], nrow = 3L))[affected] >= 1 - fp))
  }
  list(Q = q, G = g)
}

native_seed_lfmm_values <- function(project, repetitions) {
  expect_identical(project@n, 30L)
  expect_identical(project@L, 48L)
  expect_identical(project@D, 2L)
  lapply(1:2, function(d) {
    z <- z.scores(project, K = 2L, d = d, all = FALSE)
    p <- lfmm.pvalues(project, K = 2L, d = d, all = FALSE,
                     genomic.control = FALSE, lambda = 1)$pvalues
    expect_identical(dim(z), c(48L, repetitions))
    expect_true(all(is.finite(z)))
    expect_length(p, 48L)
    expect_true(all(is.finite(p) & p >= 0 & p <= 1))
    z
  })
}

test_that("sNMF preserves signed seeds and repeats fixed-seed outputs", {
  native_seed_inputs(function() {
    seeds <- c(42L, 42L, 0L, -2L, -2L, .Machine$integer.max)
    project <- snmf("tiny.geno", K = 2L, seed = seeds, repetitions = 6L,
                    project = "new", iterations = 80L, CPU = 1L)
    expect_length(project@runs, 6L)
    native_seed_metadata(project, seeds)
    saved <- load.snmfProject(paste0(project@projDir, project@snmfProject.file))
    native_seed_metadata(saved, seeds)
    values <- lapply(1:6, function(run) native_seed_snmf_values(project, run))
    expect_identical(values[[1]], values[[2]])
    expect_identical(values[[4]], values[[5]])
  })
})

test_that("LFMM accepts integer seed boundaries and repeats fixed-seed outputs", {
  native_seed_inputs(function() {
    seeds <- c(42L, 42L, 0L, -2L, -2L, .Machine$integer.max)
    project <- lfmm("tiny.lfmm", "tiny.env", K = 2L, seed = seeds,
                    repetitions = 6L, project = "new", all = FALSE,
                    iterations = 100L, burnin = 50L, CPU = 1L)
    expect_length(project@runs, 12L)
    native_seed_metadata(project, rep(seeds, each = 2L))
    values <- native_seed_lfmm_values(project, 6L)
    for (z in values) {
      expect_identical(z[, 1L], z[, 2L])
      expect_identical(z[, 4L], z[, 5L])
    }
  })
})

test_that("both native interfaces handle default, sentinel and NA seeds", {
  for (seed_args in list(list(), list(seed = -1L), list(seed = NA_integer_))) {
    native_seed_inputs(function() {
      set.seed(20261206L)
      sn <- do.call(snmf, c(list(input.file = "tiny.geno", K = 2L,
        project = "new", repetitions = 1L, iterations = 80L, CPU = 1L), seed_args))
      expect_length(sn@runs, 1L)
      sn_seeds <- native_seed_metadata(sn)
      expect_true(all(sn_seeds >= 0L & sn_seeds <= .Machine$integer.max))
      native_seed_snmf_values(sn, 1L)
      lf <- do.call(lfmm, c(list(input.file = "tiny.lfmm",
        environment.file = "tiny.env", K = 2L, project = "new", all = FALSE,
        repetitions = 1L, iterations = 100L, burnin = 50L, CPU = 1L), seed_args))
      expect_length(lf@runs, 2L)
      lf_seeds <- native_seed_metadata(lf)
      expect_true(all(lf_seeds >= 0L & lf_seeds <= .Machine$integer.max))
      expect_identical(lf_seeds[1L], lf_seeds[2L])
      native_seed_lfmm_values(lf, 1L)
    })
  }
})

# Independent stream oracles for the frozen 30 x 48 fixture (no missing cells).
# Capture the successor immediately, before any expectation or file inspection.
test_that("serial masking and sNMF advance the shared stream exactly once", {
  native_seed_inputs(function() {
    single <- function(x) readBin(writeBin(x, raw(), size = 4L), "double",
                                   length(x), size = 4L)
    check_stream <- function(reference, call) {
      set.seed(42L, kind = "Mersenne-Twister")
      expected <- reference()
      state <- .Random.seed
      following <- runif(5L)
      set.seed(42L)
      force(call)
      observed <- .Random.seed
      after <- runif(5L)
      expect_identical(observed, state)
      expect_identical(after, following)
      expected
    }
    cells <- unlist(strsplit(readLines("tiny.geno"), "", fixed = TRUE))
    stopifnot(length(cells) == 1440L, !any(cells == "9"))
    mask <- function() {
      x <- cells
      x[single(runif(length(x))) < 0.1] <- "9"
      unname(apply(matrix(x, ncol = 30L, byrow = TRUE), 1L, paste0, collapse = ""))
    }
    # The wrapper first draws the sentinel replacement and seeds the mask.
    expected <- check_stream(function() {
      set.seed(as.integer(runif(1L) * .Machine$integer.max))
      mask()
    }, create.dataset("tiny.geno", "public.geno", seed = -1L, percentage = 0.1))
    expect_identical(readLines("public.geno"), expected)

    fit <- function(id, q = "", subset = 0L, percentage = 0) {
      mp33_native_snmf("tiny.geno", paste0(id, ".Q"), paste0(id, ".G"),
                       k = 2L, initial_q = q, subset = subset, percentage = percentage)
    }
    check_stream(function() runif(60L), fit("initial"))
    check_stream(function() NULL, fit("provided", q = "initial.Q"))
    check_stream(function() {
      runif(60L)
      # rand_int accumulates the bin edges in float and retries duplicates.
      edges <- Reduce(function(a, b) single(a + b), rep(1 / 48, 48L),
                      init = 0, accumulate = TRUE)[-1L]
      chosen <- integer()
      for (attempt in seq_len(100L)) {
        j <- which(single(runif(1L)) <= edges)[1L]
        if (!is.na(j)) chosen <- union(chosen, j)
        if (length(chosen) == 4L) break
      }
      stopifnot(length(chosen) == 4L)
    }, fit("subset", subset = 4L))
    expected <- check_stream(function() {
      lines <- mask()
      runif(sum(strsplit(paste0(lines, collapse = ""), "")[[1L]] == "9"))
      runif(60L)
      lines
    }, fit("internal", percentage = 0.1))
    expect_identical(readLines("tiny_I.geno"), expected)
  })
})

test_that("LFMM preserves repeated K=0 imputation and the Gibbs draw budget", {
  native_seed_inputs(function() {
    x <- readLines("tiny.lfmm")
    x[1L] <- sub("^[^ ]+", "-9", x[1L])
    writeLines(x, "missing.lfmm")
    for (k in c(0L, 2L)) {
      # K=0 imputes twice, two Bernoulli draws per missing cell per pass.
      # K=2 initializes beta, U, V, then draws gamma priors and two
      # uniforms per normal component for each of the 100 iterations.
      dimension <- 2L * 48L + 2L * 30L + 2L * 48L
      gamma <- 2L * (1000L + 15L) + (1000L + 24L) + 25L
      count <- if (k == 0L) 4L else dimension + 100L * (gamma + 2L * dimension)
      set.seed(42L)
      runif(count)
      expected <- .Random.seed
      following <- runif(5L)
      set.seed(42L)
      .C("R_LFMM", if (k == 0L) "missing.lfmm" else "tiny.lfmm",
         "serial", "tiny.env", 0L, 0L, 0L, 1L, k, 100L, 50L, 1L, 42L,
         as.integer(k == 0L), 0L, 0, 0, 0.001, 1000, TRUE, PACKAGE = "LEA")
      observed <- .Random.seed
      after <- runif(5L)
      expect_identical(observed, expected)
      expect_identical(after, following)
    }
  })
})

test_that("CPU settings preserve the sequential LFMM K=0 and sNMF K=1 routes", {
  native_seed_inputs(function() {
    lf <- function(cpu, prefix) {
      set.seed(42L)
      .C("R_LFMM", "tiny.lfmm", prefix, "tiny.env", 0L, 0L, 0L, 1L,
         0L, 4L, 2L, cpu, 42L, 0L, 0L, 0, 0, 0.001, 1000, TRUE,
         PACKAGE = "LEA")
      seed <- .Random.seed
      paths <- sort(Sys.glob(paste0(prefix, "_s1.0.*")))
      expect_length(paths, 2L)
      list(seed = seed, files = lapply(paths, readLines))
    }
    sn <- function(cpu, prefix) {
      set.seed(42L)
      q <- paste0(prefix, ".Q")
      g <- paste0(prefix, ".G")
      mp33_native_snmf("tiny.geno", q, g, k = 1L, cpu = cpu)
      seed <- .Random.seed
      expect_identical(scan(q, quiet = TRUE), rep(1, 30L))
      list(seed = seed, files = lapply(c(q, g), readLines))
    }
    expect_identical(lf(1L, "lf-one"), lf(3L, "lf-three"))
    expect_identical(sn(1L, "sn-one"), sn(3L, "sn-three"))
  })
})

test_that("LFMM parallel refusals and invalid sNMF requests precede seed mutation and outputs", {
  skip_on_os("windows")
  native_seed_inputs(function() {
    before_files <- list.files(all.files = TRUE)
    for (with_seed in c(FALSE, TRUE)) {
      if (with_seed) {
        set.seed(42L)
        seed <- .Random.seed
      } else if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) {
        rm(".Random.seed", envir = .GlobalEnv)
      }
      check_rng <- function() {
        expect_identical(exists(".Random.seed", .GlobalEnv, inherits = FALSE),
                         with_seed)
        if (with_seed) expect_identical(.Random.seed, seed)
      }

      expect_error(lfmm("tiny.lfmm", "tiny.env", K = 1L, CPU = 2L,
                        seed = -1L, project = "new"),
                   "Parallel LFMM is unavailable in LEA 3.27.2 for K > 0. Use CPU = 1.", fixed = TRUE)
      check_rng()
      expect_error(snmf("tiny.geno", K = 2L, CPU = 3L, seed = -1L,
                        project = "new", repetitions = 0L),
                   "Invalid sNMF fit or repetition arguments.", fixed = TRUE)
      check_rng()
      expect_error(.C("R_LFMM", "tiny.lfmm", "blocked", "tiny.env",
                      0L, 0L, 0L, 1L, 1L, 4L, 2L, 2L, 42L, 0L, 0L,
                      0, 0, 0.001, 1000, TRUE, PACKAGE = "LEA"),
                   "Parallel LFMM is unavailable in LEA 3.27.2 for K > 0. Use CPU = 1.", fixed = TRUE)
      check_rng()
      expect_error(mp33_native_snmf("tiny.geno", "blocked.Q", "blocked.G",
                                    k = 0L, cpu = 3L),
                   "Invalid sNMF dimensions or fit parameters.", fixed = TRUE)
      check_rng()
      expect_identical(list.files(all.files = TRUE), before_files)
    }
  })
})

test_that("sNMF parallel public fit preserves the seeded RNG stream", {
  skip_on_os("windows")
  native_seed_inputs(function() {
    previous_kind <- RNGkind()
    on.exit(do.call(RNGkind, as.list(previous_kind)), add = TRUE)
    set.seed(42L, kind = "Mersenne-Twister", normal.kind = "Inversion",
             sample.kind = "Rejection")
    invisible(runif(60L))
    expected <- .Random.seed
    following <- runif(5L)
    set.seed(42L)
    project <- snmf("tiny.geno", K = 2L, CPU = 3L, seed = 42L,
                    project = "new", repetitions = 1L, alpha = 10,
                    tolerance = 0.0001, entropy = FALSE, I = 0L,
                    iterations = 80L, ploidy = 2L)
    expect_identical(.Random.seed, expected)
    expect_identical(runif(5L), following)
    expect_length(project@runs, 1L)
    expect_identical(project@runs[[1L]]@CPU, 3L)
    native_seed_metadata(project, 42L)
    expect_identical(project@n, 30L)
    expect_identical(project@L, 48L)
    native_seed_snmf_values(project, 1L)
  })
})

test_that("sNMF ALS handles a diploid width with no partial packed word", {
  native_seed_inputs(function() {
    geno <- readLines("tiny.geno")
    stopifnot(length(geno) == 48L, all(nchar(geno) == 30L))
    # 64 loci x 3 categories gives 192 bits for both 32- and 64-bit words.
    writeLines(c(geno, geno[seq_len(16L)]), "full-words.geno")
    set.seed(42L)
    # The native helper uses alpha=10. K=2 enters ALS and both bituint products.
    fit <- mp33_native_snmf("full-words.geno", "full-words.Q", "full-words.G",
                            k = 2L)
    expect_identical(fit$n, 30L)
    expect_identical(fit$loci, 64L)
    q <- as.matrix(read.table("full-words.Q"))
    g <- as.matrix(read.table("full-words.G"))
    expect_identical(dim(q), c(30L, 2L))
    expect_identical(dim(g), c(192L, 2L))
    expect_true(all(is.finite(q)))
    expect_true(all(is.finite(g)))
  })
})
