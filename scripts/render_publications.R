# Run from the project root. Only existing aggregate results are used.
source("scripts/publication.R",encoding="UTF-8")
for (type in c("committee","technical")) {
    file <- if(type=="committee") "pricing_committee" else "pricing_review"
    title <- if(type=="committee") "Pricing committee paper" else "Motor insurance pricing and rate review"
    html <- paste0('<!doctype html><html lang="en-GB"><head><meta charset="utf-8">',
      '<meta name="viewport" content="width=device-width,initial-scale=1"><title>',
      title,' | Aws Khalid</title></head><body><main>',publication(type),'</main></body></html>')
    out <- file.path("reports",paste0(file,".html"))
    writeLines(enc2utf8(html),out,useBytes=TRUE)
    message("Created ",out)
}
if ("--pdf" %in% commandArgs(trailingOnly=TRUE)) {
    engine <- Sys.which("weasyprint")
    if (!nzchar(engine)) stop("HTML files are ready. The optional PDF build requires WeasyPrint.")
    for (name in c("pricing_committee","pricing_review")) {
        base <- file.path("reports",name)
        output <- tempfile(tmpdir="reports",fileext=".pdf")
        stopifnot(system2(engine,c(shQuote(paste0(base,".html")),shQuote(output)))==0,
                  file.size(output)>1000,file.rename(output,paste0(base,".pdf")))
        message("Created ",base,".pdf")
    }
}
