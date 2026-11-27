# Calculate bioeconomy tables, indicators, series, and input use multipliers.
#
# The latest year in arg_scn.rds is the focus of the workbooks. The result series
# cover all years. The RDS retains the source codes and labels for the calculations.
#
# Run from the repository root:
#   Rscript scripts/02-cuadros-y-resultados.R

library(dplyr)
library(tidyr)
library(stringr)
library(openxlsx2)

scn <- readRDS("data/bd/arg_scn.rds")
ANIO <- max(scn$Año)
ESCALA <- 1e3 # de millones de pesos a miles de millones de pesos

source("scripts/categorias.R") # niveles_bio, B_BIO, B_PAR, B_FUE
niveles_cpc <- c(
  "Productos agrícolas", "Productos mineros", "Manufacturas",
  "Servicios básicos", "Construcción", "Comercio", "Otros servicios"
)

# Row name: product group or adjustment
fila_cou <- function(d) {
  d |> mutate(Fila = `Grupo fila`)
}

# 1. Basic table by sector (supply, use, GDP)
# ------------------------------------------------------
cuadros_basicos <- function(a) {
  d <- scn |> filter(Año == a) |> fila_cou()
  ofe <- d |>
    filter(Cuadro == "Oferta") |>
    mutate(Col = if_else(Componente == "Producción", `Sector agregado`, Componente)) |>
    group_by(Fila, Col) |>
    summarise(v = sum(Valor) / ESCALA, .groups = "drop") |>
    pivot_wider(names_from = Col, values_from = v, values_fill = 0)
  uti <- d |>
    filter(Cuadro == "Utilización") |>
    mutate(Col = if_else(Componente == "Consumo intermedio", `Sector agregado`, Componente)) |>
    group_by(Fila, Col) |>
    summarise(v = sum(Valor) / ESCALA, .groups = "drop") |>
    pivot_wider(names_from = Col, values_from = v, values_fill = 0)
  orden <- c(niveles_cpc, "Ajuste CIF/FOB", "Compras directas")
  ord_col_o <- c(
    "A-B Sector primario", "C Manufacturas", "D-S Servicios",
    "Importaciones", "Ajuste CIF/FOB", "Impuestos menos subvenciones",
    "Márgenes de distribución"
  )
  ord_col_u <- c(
    "A-B Sector primario", "C Manufacturas", "D-S Servicios",
    "Exportaciones", "Consumo final", "Formación bruta de capital"
  )
  arreglar <- function(t, cols) {
    for (cc in setdiff(cols, names(t))) t[[cc]] <- 0
    t |>
      mutate(Fila = factor(Fila, levels = orden)) |>
      arrange(Fila) |>
      mutate(Fila = as.character(Fila)) |>
      select(Fila, all_of(cols)) |>
      mutate(Total = rowSums(across(all_of(cols))))
  }
  va <- d |>
    filter(Cuadro == "Valor Agregado") |>
    group_by(`Sector agregado`) |>
    summarise(v = sum(Valor) / ESCALA, .groups = "drop")
  list(oferta = arreglar(ofe, ord_col_o), utilizacion = arreglar(uti, ord_col_u), va = va)
}

# 2. Bioeconomic tables
# ------------------------
col_bio <- function(bio, sector) {
  # Bio ⁇ Sector in a single column key
  paste(bio, sector, sep = " | ")
}

cuadro_bio <- function(a, cuadro, componente_act) {
  d <- scn |>
    filter(Año == a, Cuadro == cuadro) |>
    fila_cou() |>
    mutate(
      Bio = `Bioeconomía Productos`,
      Col = if_else(
        Componente == componente_act,
        col_bio(`Bioeconomía Actividades`, `Sector agregado`),
        Componente
      )
    )
  grupos <- d |>
    group_by(Bio, Fila, Col) |>
    summarise(v = sum(Valor) / ESCALA, .groups = "drop") |>
    pivot_wider(names_from = Col, values_from = v, values_fill = 0)
  grupos
}

ordenar_bio <- function(t, cols_final) {
  cols_act <- COLS_ACT
  cols <- c(cols_act, cols_final)
  for (cc in setdiff(cols, names(t))) t[[cc]] <- 0
  # No column of activities can be left out of the table
  sobrantes <- setdiff(names(t), c("Bio", "Fila", cols))
  if (length(sobrantes)) stop("Columnas sin ubicar: ", paste(sobrantes, collapse = ", "))
  t |>
    select(Bio, Fila, all_of(cols)) |>
    mutate(Total = rowSums(across(all_of(cols)))) |>
    mutate(
      o1 = match(Bio, c(niveles_bio, "No aplica")),
      o2 = match(Fila, c(niveles_cpc, "Ajuste CIF/FOB", "Compras directas"))
    ) |>
    arrange(o1, o2) |>
    select(-o1, -o2)
}

cuadros_bio <- function(a) {
  of <- cuadro_bio(a, "Oferta", "Producción") |>
    ordenar_bio(c(
      "Importaciones", "Ajuste CIF/FOB", "Impuestos menos subvenciones",
      "Márgenes de distribución"
    ))
  ut <- cuadro_bio(a, "Utilización", "Consumo intermedio") |>
    ordenar_bio(c("Exportaciones", "Consumo final", "Formación bruta de capital"))
  va <- scn |>
    filter(Año == a, Cuadro == "Valor Agregado") |>
    mutate(Col = col_bio(`Bioeconomía Actividades`, `Sector agregado`)) |>
    group_by(Col) |>
    summarise(v = sum(Valor) / ESCALA, .groups = "drop")
  list(oferta = of, utilizacion = ut, va = va)
}

# 3. Summary of value added by bioeconomic activity
# -------------------------------------------------------
va_actividades <- function(a) {
  d <- scn |> filter(Año == a, Componente %in% c("Producción", "Consumo intermedio", "Valor agregado"))
  d |>
    group_by(`Bioeconomía Actividades`, Componente) |>
    summarise(v = sum(Valor) / ESCALA, .groups = "drop") |>
    pivot_wider(names_from = Componente, values_from = v) |>
    mutate(pct_va = `Valor agregado` / sum(`Valor agregado`)) |>
    rename(Bio = `Bioeconomía Actividades`) |>
    mutate(o = match(Bio, niveles_bio)) |>
    arrange(o) |>
    select(-o)
}

# Added value adjusted by the bioeconomic content of intermediate consumption.
# Section to section (7 sections ISIC), as in Vargas, Mondaini and Rodríguez (2023).
va_via_ci <- function(a) {
  d <- scn |> filter(Año == a)
  ci <- d |>
    filter(Componente == "Consumo intermedio") |>
    group_by(Seccion = `CIIU Compacto`, Nombre = `CIIU Compacto Descripción`) |>
    summarise(
      ci = sum(Valor) / ESCALA,
      ci_bio = sum(Valor[`Bioeconomía Productos` == B_BIO]) / ESCALA,
      ci_ext = sum(Valor[`Bioeconomía Productos` == B_PAR]) / ESCALA,
      .groups = "drop"
    )
  va <- d |>
    filter(Componente == "Valor agregado") |>
    group_by(Seccion = `CIIU Compacto`) |>
    summarise(va = sum(Valor) / ESCALA, .groups = "drop")
  ci |>
    left_join(va, by = "Seccion") |>
    mutate(
      pct_bio = ci_bio / ci,
      va_bio = pct_bio * va,
      o = match(Seccion, c("A", "B", "C", "D - E", "F", "G", "H - S"))
    ) |>
    arrange(o) |>
    select(-o)
}

# 4. Multipliers for the use of bioeconomic inputs
# --------------------------------------------------
# Demand model with industry technology assumption:
#   B = U * inv(diag(x)) inputs by production weight of each activity
#   D = V * inv(diag(q)) participation of each activity in each product
#   L = inv(I - D * B) direct and indirect requirements between activities
# Multiplier of activity j: b' L, where b adds the rows of B of the
# products of bioeconomy and partial bioeconomy.
# It is a measure of total use: the INDEC table is at buyer prices and
# does not separate domestic inputs from imported inputs.
multiplicadores <- function(a) {
  d <- scn |> filter(Año == a)
  act <- d |>
    filter(Componente == "Valor agregado") |>
    transmute(Actividad = `Descripción Actividades`,
              `Código` = `Código Clasificación Actividades`,
              `Bioeconomía Actividades`,
              Seccion = `CIIU Compacto`,
              `Sección CIIU` = `CIIU Compacto Descripción`,
              va = Valor)
  # Order of activities: that of the columns in the table
  orden_act <- readxl::read_excel("data/config/arg_lookups.xlsx", "actividades")$`Código Clasificación Actividades`
  act <- tibble(`Código` = orden_act) |> left_join(act, by = "Código") |> mutate(va = coalesce(va, 0))
  n_act <- nrow(act)
  dd <- d |> filter(`Tipo fila` == "Producto", `Tipo columna` == "Actividad", Cuadro != "Valor Agregado")
  prod <- sort(unique(dd$`Código fila`))
  n_p <- length(prod)
  V <- matrix(0, n_act, n_p)
  U <- matrix(0, n_p, n_act)
  pr <- dd |> filter(Componente == "Producción")
  V[cbind(match(pr$`Código columna`, act$Código), match(pr$`Código fila`, prod))] <- pr$Valor
  ci <- dd |> filter(Componente == "Consumo intermedio")
  U[cbind(match(ci$`Código fila`, prod), match(ci$`Código columna`, act$Código))] <- ci$Valor

  x <- rowSums(V)
  q <- colSums(V)
  inv_seg <- function(v) ifelse(v > 0, 1 / v, 0)
  B <- sweep(U, 2, inv_seg(x), "*")
  Dm <- sweep(V, 2, inv_seg(q), "*")
  A <- Dm %*% B
  L <- solve(diag(n_act) - A)

  bio_p <- dd |> distinct(`Código fila`, `Bioeconomía Productos`)
  clase <- bio_p$`Bioeconomía Productos`[match(prod, bio_p$`Código fila`)]
  clase[is.na(clase)] <- B_FUE
  b_bio <- colSums(B[clase == B_BIO, ])
  b_ext <- colSums(B[clase == B_PAR, ])
  m_bio <- as.vector(b_bio %*% L)
  m_ext <- as.vector(b_ext %*% L)

  res <- act |>
    mutate(
      directo = b_bio + b_ext,
      m_bio = m_bio,
      m_ext = m_ext,
      m_total = m_bio + m_ext,
      m_demanda = colSums(L),
      vbp = x / ESCALA,
      va = va / ESCALA
    )
  med <- median(res$m_total)
  dam <- median(abs(res$m_total - med))
  res <- res |>
    mutate(
      Grupo = case_when(
        m_total > med + 3 * dam ~ "1. Muy alta",
        m_total > med + 2 * dam ~ "2. Alta",
        m_total > med + 1 * dam ~ "3. Sobre la mediana",
        TRUE ~ "4. Mediana o abajo"
      )
    )
  attr(res, "mediana") <- med
  attr(res, "dam") <- dam
  res
}

# 5. Indicators by year
# ----------------------
series <- function(a) {
  d <- scn |> filter(Año == a, `Bioeconomía Productos` %in% niveles_bio)
  comp <- c(
    "Producción", "Importaciones", "Impuestos menos subvenciones",
    "Consumo intermedio", "Exportaciones", "Consumo final",
    "Formación bruta de capital"
  )
  d |>
    filter(Componente %in% comp) |>
    group_by(Componente, Bio = `Bioeconomía Productos`) |>
    summarise(v = sum(Valor) / ESCALA, .groups = "drop") |>
    group_by(Componente) |>
    mutate(pct = v / sum(v), Año = a) |>
    ungroup()
}

tasa_implicita <- function(a) {
  d <- scn |> filter(Año == a, `Bioeconomía Productos` %in% niveles_bio)
  d |>
    filter(Componente %in% c("Producción", "Impuestos menos subvenciones")) |>
    group_by(Bio = `Bioeconomía Productos`, Componente) |>
    summarise(v = sum(Valor), .groups = "drop") |>
    pivot_wider(names_from = Componente, values_from = v) |>
    mutate(tasa = `Impuestos menos subvenciones` / Producción, Año = a)
}

medidas_va <- function(a) {
  r <- va_actividades(a)
  v <- va_via_ci(a)
  tot <- sum(r$`Valor agregado`)
  tibble(
    Año = a,
    va_total = tot,
    apriori_bio = r$`Valor agregado`[r$Bio == B_BIO] / tot,
    apriori_ext = r$`Valor agregado`[r$Bio == B_PAR] / tot,
    via_ci = sum(v$va_bio) / tot
  )
}

# External trade per year: GDP balance as % and concentration of GDP
# bioeconomic exports. In current weights the levels are not compared
# between years (inflation), so they are expressed as proportions.
comercio <- function(a) {
  d <- scn |> filter(Año == a)
  pib <- sum(d$Valor[d$Componente %in% c("Valor agregado", "Impuestos menos subvenciones")])
  d |>
    filter(`Bioeconomía Productos` %in% niveles_bio, Componente %in% c("Exportaciones", "Importaciones")) |>
    group_by(Bio = `Bioeconomía Productos`) |>
    summarise(
      X = sum(Valor[Componente == "Exportaciones"]) / ESCALA,
      M = sum(Valor[Componente == "Importaciones"]) / ESCALA,
      .groups = "drop"
    ) |>
    mutate(Saldo = X - M, pib = pib / ESCALA, saldo_pib = Saldo / pib, Año = a)
}

# Bioeconomic exports by product and year, with their participation
export_bio <- function(a) {
  scn |>
    filter(Año == a, Componente == "Exportaciones", `Bioeconomía Productos` == B_BIO) |>
    group_by(Código = `Código serie`, Producto = `Nomenclatura Local de Productos`) |>
    summarise(X = sum(Valor) / ESCALA, .groups = "drop") |>
    mutate(p = X / sum(X), Año = a) |>
    arrange(desc(X)) |>
    mutate(rango = row_number())
}

# Detail by product in the year of analysis
detalle_productos <- function(a) {
  scn |>
    filter(Año == a, `Tipo fila` == "Producto") |>
    group_by(
      Código = `Código Nomenclatura Local de Productos`,
      Producto = `Nomenclatura Local de Productos`,
      Bio = `Bioeconomía Productos`,
      Grupo = `CPC Grupos`,
      Componente
    ) |>
    summarise(v = sum(Valor) / ESCALA, .groups = "drop") |>
    pivot_wider(names_from = Componente, values_from = v, values_fill = 0) |>
    mutate(
      Producto = str_squish(str_remove(Producto, "^[^ ]+( [A-Z]+)? - ")),
      # The official name starts with the smaller component of the group
      Producto = if_else(Código == "217/218", "Tortas oleaginosas y borras de algodón", Producto)
    )
}

# 6. Assemble results
# -----------------------
anios <- sort(unique(scn$Año))
resultados <- list(
  anio = ANIO,
  basicos = cuadros_basicos(ANIO),
  bio = cuadros_bio(ANIO),
  va_act = va_actividades(ANIO),
  va_ci = va_via_ci(ANIO),
  mult = multiplicadores(ANIO),
  series = bind_rows(lapply(anios, series)),
  tasas = bind_rows(lapply(anios, tasa_implicita)),
  medidas = bind_rows(lapply(anios, medidas_va)),
  comercio = bind_rows(lapply(anios, comercio)),
  export_bio = bind_rows(lapply(anios, export_bio)),
  conc = bind_rows(lapply(anios, \(a) {
    e <- export_bio(a)
    tibble(Año = a, top5 = sum(e$p[e$rango <= 5]))
  })),
  productos = detalle_productos(ANIO),
  # To validate against the published annex
  bio2018 = cuadros_bio(2018)
)
resultados$med_dam <- c(
  mediana = attr(resultados$mult, "mediana"),
  dam = attr(resultados$mult, "dam")
)
saveRDS(resultados, "data/salidas/resultados.rds")

# 7. English workbooks for the workshop
source("scripts/english-labels.R")
english <- read_english_labels("data/config/arg_lookups.xlsx")
en <- function(x) label_en(x, c(english_terms, english$terms))

translate_table <- function(d) {
  names(d) <- vapply(strsplit(names(d), " | ", fixed = TRUE), function(parts) {
    paste(en(parts), collapse = " | ")
  }, "")
  for (column in intersect(c("Row", "Bioeconomy category", "Name"), names(d))) {
    d[[column]] <- en(d[[column]])
  }
  d
}

wb <- wb_workbook(creator = "Renato Vargas")
agregar <- function(wb, nombre, titulo, df) {
  wb$add_worksheet(nombre)
  wb$add_data(sheet = nombre, x = titulo, dims = "A1")
  wb$add_font(sheet = nombre, dims = "A1", bold = TRUE, size = 13)
  wb$add_data(sheet = nombre, x = "Billions of pesos at current prices. Author’s calculations based on INDEC data.", dims = "A2")
  wb$add_data_table(sheet = nombre, x = df, dims = "A4", table_style = "TableStyleLight9", na.strings = "")
  wb$set_col_widths(sheet = nombre, cols = seq_len(ncol(df)), widths = 20)
  for (j in which(vapply(df, is.numeric, logical(1)))) {
    wb$add_numfmt(
      sheet = nombre,
      dims = wb_dims(x = df, cols = j, from_row = 4, select = "data"),
      numfmt = if (nombre == "VA by intermediate consumption") "#,##0.00" else "#,##0"
    )
  }
  wb
}
r <- resultados
wb <- agregar(wb, "Supply", sprintf("Argentina’s supply table by sector, %d", ANIO), translate_table(r$basicos$oferta))
wb <- agregar(wb, "Use", sprintf("Argentina’s use table by sector, %d", ANIO), translate_table(r$basicos$utilizacion))
wb <- agregar(wb, "Bioeconomy supply", sprintf("Argentina’s bioeconomy supply, %d", ANIO), translate_table(r$bio$oferta))
wb <- agregar(wb, "Bioeconomy use", sprintf("Argentina’s bioeconomy use, %d", ANIO), translate_table(r$bio$utilizacion))
va_ci <- translate_table(r$va_ci)
names(va_ci) <- c("Section", "Section name", "Intermediate consumption", "Bioeconomy inputs",
                  "Partial bioeconomy inputs", "Gross value added", "Bioeconomy share of inputs", "Bioeconomy value added")
wb <- agregar(wb, "VA by intermediate consumption", sprintf("Argentina’s value added by intermediate consumption, %d", ANIO), va_ci)
wb$add_worksheet("Multipliers")
wb$add_data_table(
  sheet = "Multipliers",
  x = r$mult |>
    arrange(desc(m_total)) |>
    transmute(
      Code = Código, Activity = unname(english$activities[Código]), `ISIC section` = `Sección CIIU`,
      `Activity bioeconomy category` = en(`Bioeconomía Actividades`),
      `Direct requirement` = directo, `Bioeconomy multiplier` = m_bio,
      `Partial bioeconomy multiplier` = m_ext, `Total use multiplier` = m_total,
      `Demand multiplier` = m_demanda, Group = en(Grupo), `Gross output` = vbp, `Value added` = va
    ),
  table_style = "TableStyleLight9"
)
wb$set_col_widths(sheet = "Multipliers", cols = 1:12, widths = 21)
wb$set_col_widths(sheet = "Multipliers", cols = 2, widths = 55)
wb$save(sprintf("data/salidas/ARG_cuadros_bioeconomia_%d.xlsx", ANIO))

# 8. Flat data for the most recent year
bd <- scn |>
  filter(Año == ANIO) |>
  mutate(
    `Product label (English)` = coalesce(unname(english$products[`Código fila`]), unname(english$special[`Código fila`])),
    `Activity label (English)` = unname(english$activities[`Código columna`]),
    across(c(Cuadro, Componente, `Tipo fila`, `Grupo fila`, `Tipo columna`, Unidades,
             `Bioeconomía Productos`, `CPC Grupos`, `Bioeconomía Actividades`,
             `CIIU Compacto Descripción`, `Sector agregado`), en),
    across(where(is.character), \(x) replace_na(x, "Not applicable"))
  ) |>
  select(-Precios, -Transacciones) |>
  relocate(`Product label (English)`, .after = `Nomenclatura Local de Productos`) |>
  relocate(`Activity label (English)`, .after = `Descripción Actividades`) |>
  as.data.frame()
names(bd) <- en(names(bd))

lee <- data.frame(
  Field = c("Table", "Component", "Value", "Product bioeconomy category", "Product group",
            "Product label (English)", "Activity bioeconomy category", "Aggregated sector",
            "Compact ISIC group", "Activity label (English)", "Row code / Column code"),
  Description = c(
    "Supply, use, or value added.",
    "Harmonized SUT component, such as output, imports, intermediate consumption, or value added.",
    sprintf("Millions of pesos at current prices, as published by INDEC for %d. Includes nonzero cells.", ANIO),
    "Bioeconomy category of the product in the SUT row.",
    "Local product group.",
    sprintf("English label for the local product (%d products in %d).", n_distinct(scn$`Código fila`[scn$Año == ANIO & scn$`Tipo fila` == "Producto"]), ANIO),
    "Bioeconomy category of the activity in the SUT column.",
    "Primary sector, manufacturing, or services.",
    "Aggregated group in the workshop classification.",
    "English label for the local activity (107 activities).",
    "INDEC’s row code (product or adjustment) and column code (activity or transaction)."
  )
)

wbb <- wb_workbook(creator = "Renato Vargas")
wbb$add_worksheet("Read me")
wbb$add_data(sheet = "Read me", x = sprintf("Argentina’s bioeconomy account data, %d", ANIO), dims = "A1")
wbb$add_font(sheet = "Read me", dims = "A1", bold = TRUE, size = 14)
wbb$add_data(
  sheet = "Read me",
  x = c(
    "The Data sheet contains one row per nonzero cell in the original INDEC supply and use tables.",
    "Filter by table, component, product, or activity. The workbook includes English labels and the original Spanish descriptions.",
    "Explore results and reclassify products and activities with the English bioeconomy tool.",
    "https://renatovargas.github.io/bioeconomy-workshop/tool.html"
  ),
  dims = "A3"
)
wbb$add_data_table(sheet = "Read me", x = lee, dims = "A9", table_style = "TableStyleLight9")
wbb$set_col_widths(sheet = "Read me", cols = 1:2, widths = c(34, 120))
wbb$add_worksheet("Data")
wbb$add_data_table(sheet = "Data", x = bd, table_name = "BD_ARG", table_style = "TableStyleLight9")
wbb$set_col_widths(sheet = "Data", cols = seq_len(ncol(bd)), widths = 22)
wbb$set_active_sheet("Read me")
wbb$save(sprintf("data/bd/ARG_SCN_BD_%d.xlsx", ANIO))

cat("Done\n")
