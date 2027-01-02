library(servr)

# Test rmdv2() with custom pattern matching .R files
local({
  d = tempfile('servr_rmdv2_r_')
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)

  writeLines('1 + 1', file.path(d, 'doc.R'))
  writeLines('# Title', file.path(d, 'ignored.Rmd'))

  built = character()
  s = rmdv2(
    d,
    script = function(input, output) {
      built <<- c(built, basename(input))
      writeLines('<html>ok</html>', output)
    },
    in_session = TRUE,
    daemon = TRUE,
    browser = FALSE,
    verbose = FALSE,
    pattern = '[.]R$'
  )
  on.exit(s$stop_server(), add = TRUE)

  stopifnot(
    identical(built, 'doc.R'),
    file.exists(file.path(d, 'doc.html')),
    !file.exists(file.path(d, 'ignored.html'))
  )
})

# Test rmdv2() default pattern still compiles only .Rmd files
local({
  d = tempfile('servr_rmdv2_default_')
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)

  writeLines('1 + 1', file.path(d, 'ignored.R'))
  writeLines('# Title', file.path(d, 'doc.Rmd'))

  built = character()
  s = rmdv2(
    d,
    script = function(input, output) {
      built <<- c(built, basename(input))
      writeLines('<html>ok</html>', output)
    },
    in_session = TRUE,
    daemon = TRUE,
    browser = FALSE,
    verbose = FALSE
  )
  on.exit(s$stop_server(), add = TRUE)

  stopifnot(
    identical(built, 'doc.Rmd'),
    file.exists(file.path(d, 'doc.html')),
    !file.exists(file.path(d, 'ignored.html'))
  )
})

# Test rmdv1() with custom pattern and anchored regex
local({
  d = tempfile('servr_rmdv1_pattern_')
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)

  writeLines('# Target', file.path(d, 'target.Rmarkdown'))
  writeLines('# Other', file.path(d, 'other.Rmarkdown'))

  built = character()
  s = rmdv1(
    d,
    script = function(input, output) {
      built <<- c(built, basename(input))
      writeLines('<html>ok</html>', output)
    },
    in_session = TRUE,
    daemon = TRUE,
    browser = FALSE,
    verbose = FALSE,
    pattern = '^target[.]Rmarkdown$'
  )
  on.exit(s$stop_server(), add = TRUE)

  stopifnot(
    identical(built, 'target.Rmarkdown'),
    file.exists(file.path(d, 'target.html')),
    !file.exists(file.path(d, 'other.html'))
  )
})

# Test obsolete_out() output path calculation across patterns and dirs
local({
  d = tempfile('servr_obsolete_')
  in_dir = file.path(d, 'src')
  out_dir = file.path(d, 'out')
  dir.create(in_dir, recursive = TRUE)
  dir.create(out_dir, recursive = TRUE)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)

  writeLines('1 + 1', file.path(in_dir, 'foo.R'))
  res = servr:::obsolete_out(in_dir, out_dir, pattern = '^foo[.]R$', outext = '.html')
  stopifnot(
    nrow(res) == 1L,
    res[1L, 1L] == file.path(in_dir, 'foo.R'),
    res[1L, 2L] == file.path(out_dir, 'foo.html')
  )
})

# Test end-to-end rmarkdown::render() on .R files when pandoc is available
if (requireNamespace('rmarkdown', quietly = TRUE) && rmarkdown::pandoc_available('2.8')) {
  local({
    d = tempfile('servr_rmdv2_render_')
    dir.create(d)
    on.exit(unlink(d, recursive = TRUE), add = TRUE)

    writeLines(c("#' # Hello", '1 + 1'), file.path(d, 'script.R'))
    s = rmdv2(
      d,
      daemon = TRUE,
      browser = FALSE,
      verbose = FALSE,
      pattern = '[.]R$'
    )
    on.exit(s$stop_server(), add = TRUE)

    stopifnot(file.exists(file.path(d, 'script.html')))
  })
}
