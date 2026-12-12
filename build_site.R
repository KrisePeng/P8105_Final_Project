# Run from project root; never overwrite approved HTML.
for (p in c('rmarkdown','xml2','tidyverse','flexdashboard')) if (!requireNamespace(p, quietly=TRUE)) stop('Install R package: ',p)
stopifnot(file.exists('website_templates/index.html'))
root <- normalizePath(getwd(), winslash='/')
processed <- file.path(root,'Data processing','data','processed')
if (!file.exists(file.path(processed,'rq3_analysis.rds'))) {
  stopifnot(all(file.exists(file.path(processed,c('rq3_complaints.rds','acs_zcta.csv','pluto_bbl.rds')))))
  message('Rebuilding missing RQ3 dataset using original analysis notebook')
  rmarkdown::render(file.path(root,'Data processing','rq3_analysis.Rmd'), output_dir=tempdir(), knit_root_dir=file.path(root,'Data processing'), envir=new.env(parent=globalenv()))
  stopifnot(file.exists(file.path(processed,'rq3_analysis.rds')))
}
raw <- tempfile('cold-raw-'); dir.create(raw)
for (page in c('index','rq1','rq2','rq3','report','about')) rmarkdown::render(paste0(page,'.Rmd'), output_options=list(self_contained=FALSE), output_dir=raw, knit_root_dir=root, envir=new.env(parent=globalenv()))
rmarkdown::render('dashboard.Rmd', output_format='flexdashboard::flex_dashboard', output_dir=raw, knit_root_dir=root, envir=new.env(parent=globalenv()))
output <- tempfile('website-preview-',tmpdir=root); dir.create(output)
source('assemble_site.R',local=TRUE)
message('Open: ',file.path(output,'index.html'))
