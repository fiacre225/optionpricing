#!/usr/bin/env Rscript
# Interface CLI interactive. Prérequis : package installé
#   R CMD INSTALL "C:/chemin/vers/quant_project"
# Puis : Rscript "C:/.../quant_project/library/.../cli.R"
# Ou depuis le dossier d'installation du package :
#   system.file("scripts", "cli.R", package = "optionpricing")
#   puis Rscript <chemin_retourné>

local({
  root <- Sys.getenv("OPTIONPRICING_PKG_ROOT", unset = "")
  if (nzchar(root) && file.exists(file.path(root, "DESCRIPTION"))) {
    # Chargement en développement sans installation (fichiers R du package)
    env <- new.env(parent = getNamespace("stats"))
    for (f in sort(list.files(file.path(root, "R"), full.names = TRUE, pattern = "\\.[Rr]$"))) {
      sys.source(f, envir = env)
    }
    attach(env, name = "optionpricing:dev", warn.conflicts = FALSE)
  } else if (requireNamespace("optionpricing", quietly = TRUE)) {
    suppressPackageStartupMessages(library(optionpricing))
  } else {
    stop(
      "Package optionpricing introuvable. Installez-le (R CMD INSTALL) ou définissez ",
      "la variable d'environnement OPTIONPRICING_PKG_ROOT vers la racine du package.",
      call. = FALSE
    )
  }
})

read_line <- function(prompt) {
  if (interactive()) {
    readline(prompt)
  } else {
    cat(prompt, sep = "")
    x <- readLines(stdin(), n = 1, warn = FALSE)
    if (length(x) == 0L) {
      return("")
    }
    x[[1L]]
  }
}

read_scalar <- function(label, default = NULL) {
  prompt <- if (is.null(default)) {
    sprintf("%s : ", label)
  } else {
    sprintf("%s [%s] : ", label, default)
  }
  x <- read_line(prompt)
  if (length(x) == 0L || is.na(x)) {
    x <- ""
  } else {
    x <- trimws(x)
  }
  if (!nzchar(x) && !is.null(default)) {
    return(default)
  }
  x
}

parse_num <- function(x, name) {
  v <- suppressWarnings(as.numeric(x))
  if (is.na(v)) {
    stop(sprintf("Valeur numérique invalide pour %s.", name), call. = FALSE)
  }
  v
}

main <- function() {
  cat("=== Optionpricing — Black-Scholes (CLI) ===\n")
  cat("Entrez les paramètres (Entrée seule = défaut entre crochets).\n")
  cat("Tapez q à la première question pour quitter.\n\n")

  typ <- tolower(trimws(read_scalar("Type (call/put)", "call")))
  if (identical(typ, "q")) {
    cat("Au revoir.\n")
    return(invisible(NULL))
  }
  if (!typ %in% c("call", "put")) {
    stop('Type doit être "call" ou "put".', call. = FALSE)
  }

  S <- parse_num(read_scalar("Prix spot S", "100"), "S")
  K <- parse_num(read_scalar("Strike K", "100"), "K")
  r <- parse_num(read_scalar("Taux sans risque r (continu, ex. 0.05)", "0.05"), "r")
  sigma <- parse_num(read_scalar("Volatilité sigma (décimal, ex. 0.2)", "0.2"), "sigma")
  T <- parse_num(read_scalar("Maturité T (années)", "1"), "T")

  res <- bs_price_and_greeks(S, K, r, sigma, T, type = typ)
  g <- res$greeks

  cat("\n--- Résultats ---\n")
  cat(sprintf("Prix %s : %.6f\n", typ, res$price))
  cat(sprintf("Delta    : %.6f\n", g$delta))
  cat(sprintf("Gamma    : %.6f\n", g$gamma))
  cat(sprintf("Vega (∂/∂sigma)     : %.6f\n", g$vega))
  cat(sprintf("Vega (+1 pt de vol) : %.6f\n", g$vega_1pct))
  cat(sprintf("Theta (par an)      : %.6f\n", g$theta))
  cat(sprintf("Theta (par jour)    : %.6f\n", g$theta_per_day))
  cat(sprintf("Rho (∂/∂r)          : %.6f\n", g$rho))
  cat(sprintf("Rho (+1 pt de taux) : %.6f\n", g$rho_1pct))
  cat("-----------------\n")
  invisible(res)
}

main()
