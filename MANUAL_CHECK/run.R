# Windows maintainer check. The CMD launcher starts an isolated Rscript session.
options(warn = 1)
here <- normalizePath(".", winslash = "/")
root <- dirname(here)
stopifnot(file.exists("SHA256SUMS.txt"), file.exists("../DESCRIPTION"))
out <- file.path(here, "results", paste0(format(Sys.time(), "%Y%m%d-%H%M%S"), "-", Sys.getpid()))
stopifnot(dir.create(out, recursive = TRUE))
message("Results: ", out)
rebuild <- "rebuild" %in% commandArgs(TRUE)
home <- file.path(dirname(root), "radarsunburst-checks")
runtime <- file.path(home, "runtimes")
bins <- c(file.path(home, "TinyTeX/bin/windows"), Sys.getenv("RSTUDIO_PANDOC"),
          "D:/Rstudio&R/RStudio/resources/app/bin/quarto/bin/tools",
          file.path(runtime, "tidy/tidy-5.8.0-win64/bin"))
Sys.setenv(PATH = paste(c(bins[dir.exists(bins)], Sys.getenv("PATH")), collapse = .Platform$path.sep),
           NOT_CRAN = "false", LANGUAGE = "en", R_PROFILE_USER = "NUL", R_ENVIRON_USER = "NUL",
           "_R_CHECK_FORCE_SUGGESTS_" = "TRUE", "_R_CHECK_SYSTEM_CLOCK_" = "TRUE")
r <- file.path(R.home("bin"), "R.exe")
devel <- Sys.getenv("RADARSUN_R_DEVEL", file.path(runtime, "R-devel/bin/x64/R.exe"))
rs <- file.path(R.home("bin"), "Rscript.exe")
record <- character()
report <- file.path(out, "index.html")
add <- function(text) {
  message(text)
  record <<- c(record, text)
  writeLines(record, file.path(out, "summary.txt"), useBytes = TRUE)
}
run <- function(exe, args, log) {
  message("  ", basename(exe), " ", paste(args, collapse = " "))
  status <- system2(exe, shQuote(args), stdout = log, stderr = log)
  if (status != 0L) stop("Exit ", status, " / ", log)
}
enter <- function(folder) {
  stopifnot(dir.create(folder))
  setwd(folder)
}
check <- function(label, exe, strict) {
  add(paste("开始", label))
  if (!file.exists(exe)) stop("Missing R: ", exe)
  enter(file.path(out, label))
  on.exit(setwd(out))
  run(exe, c("CMD", "check", if (strict) "--as-cran", tarball), "console.log")
  log <- "radarsunburst.Rcheck/00check.log"
  lines <- readLines(log, warn = FALSE, encoding = "UTF-8")
  final <- grep("^Status:", lines, value = TRUE)
  version <- grep("^\\* using R ", lines, value = TRUE)
  if (length(final) != 1L || length(version) != 1L || !("* DONE" %in% lines) ||
      !grepl("^Status: (OK|[1-9][0-9]* NOTEs?)$", final)) stop("Incomplete or failed: ", log)
  required <- c("examples", "tests", "re-building of vignette outputs", "PDF version of manual",
                "package vignettes")
  if (strict) required <- c(required, "HTML version of manual", "CRAN incoming feasibility",
                            "for future file timestamps")
  for (part in required) {
    step <- lines[startsWith(lines, paste0("* checking ", part, " ..."))]
    if (length(step) != 1L || !grepl(" (OK|NOTE)$", step)) stop("Missing check: ", part)
  }
  tests <- readLines("radarsunburst.Rcheck/tests/testthat.Rout", warn = FALSE)
  result <- grep("FAIL 0 \\| WARN 0 \\| SKIP 0 \\| PASS [1-9]", tests, value = TRUE)
  if (!length(result)) stop("Inspect testthat.Rout for failures or skips")
  add(paste(label, sub("^\\* using ", "", version), final, tail(result, 1)))
  if (grepl("NOTE", final)) {
    notes <- grep("^\\* .* NOTE$", lines)
    if (!length(notes)) stop("Inspect NOTE in ", log)
    for (i in notes) {
      end <- min(c(which(seq_along(lines) > i & startsWith(lines, "* ")), length(lines)+1L))
      add(paste(lines[i:(end-1L)], collapse = "\n"))
    }
  }
  stopifnot(identical(sha(tarball), actual))
}
sha <- function(path) digest::digest(file = path, algo = "sha256")
setwd(out)
failed <- FALSE
attempt <- function(label, expr) {
  tryCatch(force(expr), error = function(e) {
    failed <<- TRUE
    add(paste("未通过或未完成", label, conditionMessage(e)))
  })
}
attempt("准备源码包", {
  add(if (rebuild) "本地重新构建，仅用于练习" else "核对已记录的候选包")
  add(R.version.string)
  if (!requireNamespace("digest", quietly = TRUE)) stop("Missing digest")
  if (rebuild) {
    # Windows R copies the entire tree before applying .Rbuildignore. Keep
    # active log handles out of that copy, including simultaneous review runs.
    stage <- file.path(tempdir(), "radarsunburst")
    stopifnot(dir.create(stage))
    inputs <- list.files(root, all.files = TRUE, no.. = TRUE)
    for (pattern in readLines(file.path(root, ".Rbuildignore"), warn = FALSE)) {
      if (nzchar(pattern)) inputs <- inputs[!grepl(pattern, inputs, perl = TRUE, ignore.case = TRUE)]
    }
    stopifnot(!any(c("MANUAL_CHECK", ".git") %in% inputs),
              all(file.copy(file.path(root, inputs), stage, recursive = TRUE, copy.date = TRUE)))
    run(r, c("CMD", "build", stage), "build.log")
    files <- list.files(out, pattern = "^radarsunburst_.*[.]tar[.]gz$", full.names = TRUE)
    stopifnot(length(files) == 1L)
    tarball <- files[[1L]]
  } else {
    pin <- scan(file.path(here, "SHA256SUMS.txt"), what = "", quiet = TRUE)
    stopifnot(length(pin) == 2L, grepl("^radarsunburst_[0-9.]+[.]tar[.]gz$", pin[2L]))
    src <- file.path(root, "artifacts/release", pin[2L])
    if (!file.exists(src)) stop("Missing ", src, ". See README.md or use 02_REBUILD.cmd.")
    tarball <- file.path(out, pin[2L])
    stopifnot(file.copy(src, tarball))
    if (sha(tarball) != pin[1L]) stop("SHA-256 mismatch. Stopped before running package.")
  }
  actual <- sha(tarball)
  add(paste(basename(tarball), "SHA-256", actual))
  files <- utils::untar(tarball, list = TRUE)
  writeLines(files, "contents.txt")
  stopifnot(all(startsWith(files,"radarsunburst/")),
            !any(grepl("^radarsunburst/(MANUAL_CHECK|tools|docs|artifacts|output|tmp)/|[.](exe|dll|so)$", files)),
            all(paste0("radarsunburst/", c("DESCRIPTION","LICENSE","NAMESPACE","tests/testthat.R",
                "data/radar_sunburst_demo.rda","inst/doc/radar-sunburst.html")) %in% files))
  add(sprintf("包内清单 %d 项，压缩包 %.2f MB", length(files), file.size(tarball)/1e6))
  add(paste("工具位置", paste(Sys.which(c("pandoc","pdflatex","tidy")), collapse = " | ")))
})
if (!failed) {
  attempt("安装与图形练习", {
    enter(file.path(out, "exercise"))
    lib <- file.path(getwd(), "library")
    stopifnot(dir.create(lib))
    run(r, c("CMD", "INSTALL", "-l", lib, tarball), "install.log")
    Sys.setenv(R_LIBS = lib)
    tryCatch({
      run(rs, c("--vanilla", file.path(root, "tools/installed-smoke.R")), "smoke.log")
      run(rs, c("--vanilla", file.path(here, "charts.R")), "charts.log")
    }, finally = Sys.unsetenv("R_LIBS"))
    add("新会话已验证五个函数、数值、错误提示、PNG 和 HTML。请手动查看图形。")
  })
  setwd(out)
  attempt("普通检查", check("01-basic", r, FALSE))
  attempt("本机严格检查", check("02-strict", r, TRUE))
  attempt("开发版严格检查", check("03-devel", devel, TRUE))
}
setwd(out)
status <- if (failed) "有失败或未完成的项目" else if (any(grepl("NOTE", record))) "检查运行完毕，需阅读 NOTE" else "本机检查运行完毕，等待人工复核"
add(status)
page <- readLines(file.path(here, "report.template"), encoding = "UTF-8")
page[page == "@SUMMARY@"] <- paste(gsub("<", "&lt;", gsub("&", "&amp;", record, fixed = TRUE), fixed = TRUE), collapse = "\n")
page[page == "@STATUS@"] <- status
writeLines(enc2utf8(page), report, useBytes = TRUE)
message(report)
if (!nzchar(Sys.getenv("RADSUN_NO_OPEN"))) shell.exec(normalizePath(report))
quit(status = if (failed) 1L else 0L)
