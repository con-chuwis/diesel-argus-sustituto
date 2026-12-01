# Carga las funciones del repo y apunta a sus datos (las pruebas corren desde tests/testthat/, sin red).
RAIZ <- normalizePath(file.path("..", ".."))
for (f in list.files(file.path(RAIZ, "R"), pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")
CRUDO <- file.path(RAIZ, "datos", "crudo")
GOB <- cifras_gobierno(file.path(RAIZ, "datos", "gobierno", "cifras.csv"))
