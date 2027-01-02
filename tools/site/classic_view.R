# Embed only numeric vectors, matrices and short labels from the knitted example.
# HTML escaping keeps the JSON intact through Pandoc and both site renderers.
classic_view <- function(kind, ...) {
  values <- jsonlite::toJSON(list(...), auto_unbox = TRUE, digits = 12)
  cat(sprintf('<div class="classic-lab" data-classic="%s" data-values="%s"></div>\n',
              kind, htmltools::htmlEscape(as.character(values), attribute = TRUE)))
}
