# Identidad de usuario: información de presentación, no autorización ----
.template_groups <- function(groups) {
  if (is.null(groups) || !length(groups)) return("SIN GRUPO")
  groups <- trimws(as.character(groups))
  groups <- groups[!is.na(groups) & nzchar(groups)]
  if (!length(groups)) return("SIN GRUPO")
  unique(stringr::str_to_upper(groups))
}
