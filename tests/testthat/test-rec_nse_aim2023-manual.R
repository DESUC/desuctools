# Tests de rec_nse_aim2023 contra el manual GSE AIM 2023 ----
#
# Fuente: Actualización y Manual de Aplicación GSE AIM 2023, lámina 14
# (https://aimchile.cl/wp-content/uploads/2025/06/Actualizacion-y-Manual-GSE-AIM-2023.pdf).
# Cubre RULE-021 (matriz de 210 celdas) y RULE-022 (el GSE queda en el
# orden de entrada), aprobadas en MODERNIZATION_BRIEF.md (Q-021, RULE-022).

# Matriz de la lámina 14: educación PSH (nivel 1-5) x ocupación PSH (nivel 1-6),
# columnas YPCE1..YPCE7.
manual_gse <- read.table(
  header = TRUE,
  stringsAsFactors = FALSE,
  text = "
edu ocu Y1 Y2 Y3 Y4 Y5 Y6 Y7
1 1 E E D C3 C3 C2 C2
2 1 E E D C3 C3 C2 C2
1 2 E D D C3 C3 C2 C2
2 2 E D D C3 C2 C2 C2
3 1 E D D C3 C2 C2 C2
1 3 E D D C3 C2 C2 C2
2 3 E D D C3 C2 C2 C2
3 2 E D D C3 C2 C2 C2
1 4 E D D C3 C2 C2 C2
3 3 E D C3 C3 C2 C2 C1b
2 4 E D C3 C3 C2 C2 C1b
4 1 E D C3 C3 C2 C2 C1b
1 5 E D C3 C3 C2 C2 C1b
3 4 E D C3 C3 C2 C2 C1b
2 5 E D C3 C3 C2 C1b C1b
4 2 D D C3 C3 C2 C1b C1b
4 3 D D C3 C2 C2 C1b C1b
3 5 D D C3 C2 C2 C1b C1b
5 1 D D C3 C2 C2 C1b C1b
1 6 D D C3 C2 C2 C1b C1b
4 4 D D C3 C2 C2 C1b C1b
2 6 D D C3 C2 C1b C1b C1b
5 2 D C3 C3 C2 C1b C1b C1b
5 3 D C3 C3 C2 C1b C1b C1b
3 6 D C3 C3 C2 C1b C1b C1a
4 5 D C3 C3 C2 C1b C1b C1a
5 4 D C3 C2 C2 C1b C1b C1a
4 6 D C3 C2 C2 C1b C1a C1a
5 5 D C3 C2 C2 C1b C1a C1a
5 6 C3 C3 C2 C1b C1a C1a AB
"
)

# Un código crudo del cuestionario (láminas 17 y 18) por cada nivel AIM.
edu_crudo <- c(2L, 3L, 4L, 6L, 9L) # nivel 1..5
ocu_crudo <- c(1L, 2L, 3L, 7L, 8L, 9L) # nivel 1..6

esperado_manual <- function(edu_nivel, ocu_nivel, ypce) {
  fila <- manual_gse$edu == edu_nivel & manual_gse$ocu == ocu_nivel
  manual_gse[fila, paste0("Y", ypce)]
}

celdas <- expand.grid(edu = 1:5, ocu = 1:6, ypce = 1:7)

test_that("rec_nse_aim2023 reproduce las 210 celdas de la lámina 14", {
  obtenido <- rec_nse_aim2023(
    edu_crudo[celdas$edu],
    ocu_crudo[celdas$ocu],
    celdas$ypce,
    factor = TRUE
  )
  esperado <- mapply(esperado_manual, celdas$edu, celdas$ocu, celdas$ypce)

  expect_length(obtenido, 210L)
  expect_identical(as.character(obtenido), unname(esperado))
})

test_that("las dos celdas corregidas siguen el manual (Q-021)", {
  # Técnica/Univ incompleta x Empleados de oficina, YPCE7
  expect_identical(
    as.character(rec_nse_aim2023(6L, 7L, 7L, factor = TRUE)),
    "C1b"
  )
  # Univ completa x Oficiales, operarios y artesanos, YPCE2
  expect_identical(
    as.character(rec_nse_aim2023(9L, 2L, 2L, factor = TRUE)),
    "C3"
  )
})

test_that("todos los códigos crudos 1-10 de educación y ocupación se aceptan", {
  expect_no_error(rec_nse_aim2023(1:10, 1:10, rep(1L, 10)))
  # Ocupación 10 (Profesionales, científicos e intelectuales) es nivel 6,
  # igual que 9 (Alto ejecutivo).
  expect_identical(
    rec_nse_aim2023(9L, 10L, 7L, factor = TRUE),
    rec_nse_aim2023(9L, 9L, 7L, factor = TRUE)
  )
})

test_that("el GSE se devuelve en el orden de entrada con filas repetidas (RULE-022)", {
  obtenido <- rec_nse_aim2023(
    c(1, 10, 1, 10),
    c(1, 9, 1, 9),
    c(1, 7, 1, 7),
    factor = TRUE
  )
  expect_identical(as.character(obtenido), c("E", "AB", "E", "AB"))
})

test_that("NA y 99 en la primera posición no desplazan el resto (RULE-022)", {
  obtenido <- rec_nse_aim2023(
    c(NA, 1, 3),
    c(5, 9, 7),
    c(1, 1, 1),
    factor = TRUE
  )
  expect_identical(
    as.character(obtenido),
    c(
      NA,
      as.character(rec_nse_aim2023(1, 9, 1, factor = TRUE)),
      as.character(rec_nse_aim2023(3, 7, 1, factor = TRUE))
    )
  )

  obtenido_99 <- rec_nse_aim2023(c(10, 99, 10), c(9, 9, 99), c(7, 7, 7))
  expect_identical(as.integer(obtenido_99), c(7L, NA, NA))
})

test_that("cada fila recibe el GSE de su propia combinación (propiedad)", {
  set.seed(20261126)
  n <- 500
  edu <- sample(c(1:10, 99, NA), n, replace = TRUE)
  ocu <- sample(c(1:10, 99, NA), n, replace = TRUE)
  ing <- sample(c(1:7, 99, NA), n, replace = TRUE)

  vectorial <- rec_nse_aim2023(edu, ocu, ing, factor = TRUE)
  fila_a_fila <- vapply(
    seq_len(n),
    function(i) {
      as.character(rec_nse_aim2023(edu[i], ocu[i], ing[i], factor = TRUE))
    },
    character(1)
  )
  expect_identical(as.character(vectorial), fila_a_fila)
})

test_that("la salida labelled conserva códigos y etiquetas", {
  obtenido <- rec_nse_aim2023(c(10, 1), c(9, 1), c(7, 1))
  expect_s3_class(obtenido, "haven_labelled")
  expect_identical(as.integer(obtenido), c(7L, 1L))
  expect_identical(
    labelled::val_labels(obtenido),
    stats::setNames(1:7, c("E", "D", "C3", "C2", "C1b", "C1a", "AB"))
  )
})
