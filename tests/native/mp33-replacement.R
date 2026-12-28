# Run in an isolated R session with helper-native-validation.R and the
# installed candidate. The observation of the mask uses an active binding.
system_name <- Sys.info()[["sysname"]]
supports_replacement <- system_name %in% c("Darwin", "Linux")

inventory <- function(root) sort(list.files(root, all.files = TRUE, no.. = TRUE))

file_acl <- function(path) {
  if (system_name == "Darwin") {
    lines <- system2("/bin/ls", c("-lde", shQuote(path)), stdout = TRUE)
    stopifnot(is.null(attr(lines, "status")), length(lines) >= 1L)
    return(lines[-1L])
  }
  lines <- system2("getfacl", c("-cpn", shQuote(path)), stdout = TRUE)
  stopifnot(is.null(attr(lines, "status")), length(lines) >= 3L)
  lines
}

access_state <- function(path) {
  info <- file.info(path)
  list(uid = info$uid, gid = info$gid, mode = as.integer(info$mode),
       read = unname(file.access(path, 4L)), write = unname(file.access(path, 2L)),
       acl = file_acl(path))
}

test_that("a new conversion is created and unsupported replacement is refused", {
  native_validation_dir(function(root) {
    input <- file.path(root, "matrix.lfmm")
    output <- file.path(root, "out.geno")
    writeLines(c("0 1", "1 2"), input)
    expect_identical(lfmm2geno(input, output), output)
    expect_identical(readLines(output), c("01", "12"))
    writeLines(c("2 1", "1 0"), input)
    expect_identical(lfmm2geno(input, output, force = FALSE), output)
    expect_identical(readLines(output), c("01", "12"))
    if (!supports_replacement) {
      expect_error(lfmm2geno(input, output), "use a new destination")
      expect_identical(readLines(output), c("01", "12"))
    }
    expect_identical(inventory(root), c("matrix.lfmm", "out.geno"))
  })
})

test_that("the open, filled and published mask retain the original access policy", {
  skip_if_not(supports_replacement)
  native_validation_dir(function(root) {
    input <- file.path(root, "data.geno")
    output <- file.path(root, "mask.geno")
    writeLines("01", input)
    writeLines("previous", output)
    # A write-only owner provides an effective denial oracle under the same
    # unprivileged account, including when the neighbor contains data.
    stopifnot(Sys.chmod(output, "0200", use_umask = FALSE))
    prior <- access_state(output)
    stopifnot(prior$mode == 128L, prior$read == -1L, prior$write == 0L)
    previous_size <- file.size(output)
    if (system_name == "Darwin")
      expect_length(prior$acl, 0L)
    else
      expect_setequal(prior$acl[nzchar(prior$acl)], c("user::-w-", "group::---", "other::---"))

    # GetRNGstate follows preparation. PutRNGstate follows close and precedes
    # publication. Observe both points without a timing race or a package hook.
    set.seed(42L)
    expected <- paste0(ifelse(runif(2L) < 0.5, "9", c("0", "1")), collapse = "")
    set.seed(42L)
    seed <- .Random.seed
    observed <- list()
    observe <- function(value) {
      if (!missing(value))
        seed <<- value
      neighbor <- list.files(root, pattern = "^a-lea-output-[0-9]+$", full.names = TRUE)
      if (length(neighbor) == 1L) {
        observed[[length(observed) + 1L]] <<- list(
          state = access_state(neighbor), bytes = file.size(neighbor),
          prior_size = file.size(output))
      }
      seed
    }
    rm(".Random.seed", envir = .GlobalEnv)
    tryCatch({
      makeActiveBinding(".Random.seed", observe, .GlobalEnv)
      invisible(.C("R_createDataSet", input, 42L, 0.5, output, PACKAGE = "LEA"))
    }, finally = {
      if (exists(".Random.seed", .GlobalEnv, inherits = FALSE))
        rm(".Random.seed", envir = .GlobalEnv)
      assign(".Random.seed", seed, .GlobalEnv)
    })
    sizes <- vapply(observed, function(x) x$bytes, numeric(1L))
    expect_true(any(sizes == 0) && any(sizes == file.size(output)))
    for (sample in observed) {
      expect_identical(sample$prior_size, previous_size)
      expect_identical(sample$state, prior)
    }
    expect_identical(access_state(output), prior)
    stopifnot(Sys.chmod(output, "0600", use_umask = FALSE))
    expect_identical(readLines(output), expected)
    expect_identical(inventory(root), c("data.geno", "mask.geno"))
  })
})

test_that("restrictive target ACLs and inherited neighbor ACLs prevent replacement", {
  skip_if_not(supports_replacement)
  for (inherited in c(FALSE, TRUE)) {
    native_validation_dir(function(root) {
      input <- file.path(root, "data.geno")
      output <- file.path(root, "mask.geno")
      writeLines("01", input)
      writeLines("previous", output)
      stopifnot(Sys.chmod(output, "0644", use_umask = FALSE))
      target <- if (inherited) root else output
      if (system_name == "Darwin") {
        rule <- if (inherited) "everyone allow read,file_inherit,only_inherit" else
          "user:nobody deny read"
        stopifnot(system2("/bin/chmod", c("+a", shQuote(rule), shQuote(target))) == 0L)
      } else {
        rule <- if (inherited) "d:u:65534:r--" else "u:65534:---"
        stopifnot(system2("setfacl", c("-m", rule, shQuote(target))) == 0L)
      }
      if (inherited) {
        probe <- file.path(root, "probe")
        stopifnot(file.create(probe))
        expect_true(any(grepl("inherited|user:65534:r--", file_acl(probe))))
        stopifnot(file.remove(probe))
      } else {
        expect_true(any(grepl("deny read|user:65534:---", file_acl(output))))
      }
      before <- access_state(output)
      keep <- tools::md5sum(output)
      names <- inventory(root)
      set.seed(42L)
      seed <- .Random.seed
      expect_error(.C("R_createDataSet", input, 42L, 0.5, output, PACKAGE = "LEA"),
                   "prepare output replacement.*cannot guarantee access rights")
      expect_identical(.Random.seed, seed)
      expect_identical(tools::md5sum(output), keep)
      expect_identical(access_state(output), before)
      expect_identical(inventory(root), names)
    })
  }
})
