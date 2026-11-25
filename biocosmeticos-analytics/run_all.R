# Executa os módulos R/01 a R/12 em ordem. Rode a partir da raiz do projeto.
dir.create("output", showWarnings = FALSE)

modulos <- sort(list.files("R", pattern = "^[0-9]{2}_.*\\.R$", full.names = TRUE))

for (f in modulos) {
  cat("\n▶", basename(f), "\n")
  ok <- tryCatch({
    source(f, encoding = "UTF-8")
    TRUE
  }, error = function(e) {
    msg <- sprintf("[%s] Falha em %s: %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), basename(f), conditionMessage(e))
    cat("\n❌", msg, "\n")
    write(msg, file = "output/erro.log", append = TRUE)
    FALSE
  })
  if (!ok) {
    if (interactive()) stop("Execução interrompida em ", basename(f)) else quit(save = "no", status = 1)
  }
}


