# Días hábiles de Bolivia: la ANH calcula «diariamente en días hábiles» (DS 5716 art. 4.I; RM 177/2026 art. 9).
# Feriados nacionales con suspensión de actividades (DS 1210 y decretos de cada año).
FERIADOS <- as.Date(c(
  "2026-11-02",  # Todos Santos
  "2026-12-25",  # Navidad
  "2027-01-01", "2027-01-22", "2027-02-08", "2027-02-09", "2027-03-26", "2027-05-01", "2027-05-27",
  "2027-06-21", "2027-08-06", "2027-11-02", "2027-12-25"
))

es_habil <- function(d) {
  as.POSIXlt(d)$wday %in% 1:5 & !(d %in% FERIADOS)
}

habiles <- function(desde, hasta) {
  dias <- seq(as.Date(desde), as.Date(hasta), by = "day")
  dias[es_habil(dias)]
}
