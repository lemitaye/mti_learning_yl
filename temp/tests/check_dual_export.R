source("code/helpers/export_paths.R")
stopifnot(basename(default_overleaf_dir) ==
  "The Effects of MTI on Employment: Evidence from Ethiopia")
sandbox <- tempfile('dual-export-');dir.create(sandbox);setwd(sandbox)
dir.create('local');dir.create('overleaf');writeLines('old','overleaf/table.tex')
Sys.setenv(MTI_OVERLEAF_DIR=file.path(sandbox,'overleaf'))
writeLines('v1','local/table.tex');stopifnot(mirror_output('local/table.tex','tables'))
stopifnot(identical(readLines('overleaf/tables/table.tex'),'v1'))
writeLines('v2','local/table.tex');mirror_output('local/table.tex','tables')
backup<-list.files('temp/overleaf_backups',pattern='[.]bak$',recursive=TRUE,full.names=TRUE)
stopifnot(length(backup)==1,readLines(backup)=='v1',readLines('overleaf/tables/table.tex')=='v2')
mirror_output('local/table.tex','tables');stopifnot(length(list.files('temp/overleaf_backups',pattern='[.]bak$',recursive=TRUE))==1)
Sys.setenv(MTI_OVERLEAF_DIR='');stopifnot(!mirror_output('local/table.tex','tables'))
Sys.setenv(MTI_OVERLEAF_DIR=file.path(sandbox,'nonexistent'))
w<-FALSE;withCallingHandlers(mirror_output('local/table.tex','tables'),warning=function(e){w<<-TRUE;invokeRestart('muffleWarning')})
stopifnot(w,!dir.exists('nonexistent'),readLines('local/table.tex')=='v2')
Sys.setenv(MTI_OVERLEAF_DIR=file.path(sandbox,'overleaf'))
writeLines('%PDF-figure','local/figure.pdf');mirror_output('local/figure.pdf','figures')
stopifnot(file.exists('overleaf/figures/figure.pdf'))
cat('PASS: dual destinations, overwrites, prior-version backups, unchanged-file skip, disabled/missing destination, figure path.\n')

Sys.setenv(MTI_OVERLEAF_DIR="/Users/user/Library/CloudStorage/Dropbox/Apps/Overleaf/MTI and Employment Outcomes NFR")
w <- FALSE
ok <- withCallingHandlers(mirror_output('local/table.tex','tables'),
  warning=function(e){w<<-TRUE;invokeRestart('muffleWarning')})
stopifnot(w, identical(ok,FALSE))
cat('PASS: pre-revision project is protected, including explicit environment overrides.\n')

# Stand in for the active project without touching Dropbox.
default_overleaf_dir <- file.path(sandbox, "active-project")
dir.create(default_overleaf_dir)
Sys.unsetenv("MTI_OVERLEAF_DIR")
for (name in c("tableIII.tex", "tableV.tex")) {
  src <- file.path("local", name)
  writeLines("pooled", src)
  stopifnot(mirror_output(src))
  writeLines("legacy", src)
  stopifnot(mirror_output(src, legacy = TRUE))
  stopifnot(readLines(file.path(default_overleaf_dir, "tables", name)) == "pooled",
            readLines(file.path(default_overleaf_dir, "tables",
                               sub("[.]tex$", "_legacy.tex", name))) == "legacy")
}
Sys.setenv(MTI_OVERLEAF_DIR = file.path(sandbox, "overleaf"))
stopifnot(mirror_output(src, legacy = TRUE),
          readLines("overleaf/tables/tableV.tex") == "legacy",
          !file.exists("overleaf/tables/tableV_legacy.tex"))
cat('PASS: active destination keeps pooled and legacy tables separate and explicit alternates retain legacy filenames.\n')
