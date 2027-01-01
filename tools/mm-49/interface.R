args <- commandArgs(TRUE)
lib <- normalizePath(args[1], mustWork = TRUE)
.libPaths(c(lib,.libPaths()))
ns <- loadNamespace("ModelMetrics", lib.loc = lib)
rd <- tools::Rd_db("ModelMetrics", lib.loc = lib)
aliases <- lapply(rd, function(x) {
  vapply(Filter(function(a) identical(attr(a,"Rd_tag"), "\\alias"), x), function(z) paste(z,collapse=""), "")
})
reg <- getNamespaceInfo(ns, "S3methods")
methods <- paste(reg[,1],reg[,2],sep=".")
exports <- getNamespaceExports(ns)
for (sym in sort(unique(c(exports,methods)))) {
  topics <- names(aliases)[vapply(aliases,function(n) sym %in% n,logical(1))]
  fn <- get(sym,envir=ns,inherits=FALSE)
  cat(if (sym %in% exports) "export" else "S3",sym,
      paste(deparse(args(fn)),collapse=" "),if(length(topics)) paste(topics,collapse=",") else "UNMAPPED",
      sep="\t")
  cat("\n")
}
