# Support functions for tables and charts of presentations and documents
# Converts data/output tables/ resultados.rds to HTML and graphics.

library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(knitr)

source("scripts/english-labels.R")
english <- read_english_labels("data/config/arg_lookups.xlsx")
en <- function(x) label_en(x, c(english_terms, english$terms))

source("scripts/categorias.R") # niveles_bio, B_BIO, B_PAR, B_FUE, COL_BIO, COLS_ACT
TINTA <- "#1F2A2E"
TINTA2 <- "#5B676B"
REJILLA <- "#E3E8E6"

opts_chunk$set(dev = "ragg_png", dpi = 200, dev.args = list(bg = "transparent"))

# Spanish numeric format: 1,234.5
num <- function(x, d = 0) {
  formatC(x, format = "f", digits = d, big.mark = ",", decimal.mark = ".")
}
pct <- function(x, d = 1) paste0(num(100 * x, d), "%")
celda <- function(x) {
  ifelse(is.na(x) | abs(x) < 0.5, "", num(x))
}

html_salida <- function(x) {
  asis_output(paste0("\n\n```{=html}\n", x, "\n```\n\n"))
}

# Tables of supply and use by sector
# ------------------------------------------
cuadro_basico <- function(t, tipo = c("oferta", "utilizacion"), va = NULL) {
  tipo <- match.arg(tipo)
  sec <- c("A-B Sector primario", "C Manufacturas", "D-S Servicios")
  otras <- setdiff(names(t), c("Fila", sec, "Total"))
  grupo <- if (tipo == "oferta") "Output" else "Intermediate consumption"
  cab1 <- paste0(
    "<tr><th rowspan='2' class='izq'>", grupo, " by product</th>",
    "<th colspan='3' class='grupo-sec'>", grupo, "</th>",
    paste0("<th rowspan='2'>", en(otras), "</th>", collapse = ""),
    "<th rowspan='2'>Total</th></tr>"
  )
  cab2 <- "<tr><th>A-B<br>Primary sector</th><th>C<br>Manufacturing</th><th>D-S<br>Services</th></tr>"
  filas <- apply(t, 1, function(f) {
    v <- as.numeric(f[-1])
    paste0(
      "<tr><td class='izq'>", en(f[["Fila"]]), "</td>",
      paste0("<td>", celda(v), "</td>", collapse = ""), "</tr>"
    )
  })
  tot <- colSums(t[, -1])
  total <- paste0(
    "<tr class='total'><td class='izq'>",
    if (tipo == "oferta") "Total supply" else "Total use", "</td>",
    paste0("<td>", celda(tot), "</td>", collapse = ""), "</tr>"
  )
  extra <- ""
  if (!is.null(va)) {
    v <- va$v[match(sec, va$`Sector agregado`)]
    extra <- paste0(
      "<tr class='subtotal'><td class='izq'>Gross value added</td>",
      paste0("<td>", celda(v), "</td>", collapse = ""),
      paste0(rep("<td></td>", length(otras)), collapse = ""),
      "<td>", celda(sum(v)), "</td></tr>"
    )
  }
  html_salida(paste0(
    "<table class='cou'><thead>", cab1, cab2, "</thead><tbody>",
    paste(filas, collapse = ""), total, extra, "</tbody></table>"
  ))
}

cuadro_pib <- function(b) {
  sec <- c("A-B Sector primario", "C Manufacturas", "D-S Servicios")
  vbp <- colSums(b$oferta[, sec])
  ci <- colSums(b$utilizacion[, sec])
  va <- vbp - ci
  imp <- sum(b$oferta$`Impuestos menos subvenciones`)
  fila <- function(et, v, cl = "") {
    paste0(
      "<tr class='", cl, "'><td class='izq'>", et, "</td>",
      paste0("<td>", celda(v), "</td>", collapse = ""),
      "<td>", celda(sum(v)), "</td></tr>"
    )
  }
  html_salida(paste0(
    "<table class='cou grande'><thead><tr><th class='izq'></th>",
    "<th>A-B<br>Primary sector</th><th>C<br>Manufacturing</th><th>D-S<br>Services</th><th>Total</th></tr></thead><tbody>",
    fila("(+) Gross output", vbp),
    fila("(−) Intermediate consumption", ci),
    fila("(=) Gross value added", va, "total"),
    "<tr><td class='izq'>(+) Taxes less subsidies on products</td><td></td><td></td><td></td><td>", celda(imp), "</td></tr>",
    "<tr class='total'><td class='izq'>(=) Gross domestic product at current prices</td><td></td><td></td><td></td><td>", celda(sum(va) + imp), "</td></tr>",
    "</tbody></table>"
  ))
}

# Bioeconomic tables
# ---------------------
cuadro_bio_html <- function(t, va = NULL, marcar = FALSE) {
  otras <- setdiff(names(t), c("Bio", "Fila", COLS_ACT, "Total"))
  nums <- c(COLS_ACT, otras, "Total")
  etq <- str_replace(COLS_ACT, ".* \\| ", "") |>
    str_remove("^[A-D]-?[A-S]? ") |>
    en() |>
    str_replace("Primary sector", "Primary<br>sector")
  cab1 <- paste0(
    "<tr><th rowspan='2' class='izq'></th>",
    "<th colspan='2' class='h-bio'>", en(B_BIO), "</th>",
    "<th colspan='2' class='h-ext'>", en(B_PAR), "</th>",
    "<th colspan='3' class='h-nob'>", en(B_FUE), "</th>",
    paste0("<th rowspan='2' class='vert'>", en(otras), "</th>", collapse = ""),
    "<th rowspan='2'>Total</th></tr>"
  )
  clases <- c("h-bio", "h-bio", "h-ext", "h-ext", "h-nob", "h-nob", "h-nob")
  cab2 <- paste0(
    "<tr>",
    paste0("<th class='", clases, " sub'>", etq, "</th>", collapse = ""),
    "</tr>"
  )
  fila_html <- function(et, v, cl, bio_fila = NA) {
    cel <- mapply(function(val, n) {
      cc <- ""
      if (marcar && !is.na(bio_fila)) {
        cat_act <- str_remove(n, " \\|.*$")
        es_act_bio <- cat_act %in% c(B_BIO, B_PAR)
        es_act_nob <- cat_act == B_FUE
        if (bio_fila %in% c(B_BIO, B_PAR) && es_act_nob) cc <- "subest"
        if (bio_fila == B_FUE && es_act_bio) cc <- "sobrest"
      }
      paste0("<td class='", cc, "'>", celda(val), "</td>")
    }, v, nums)
    paste0("<tr class='", cl, "'><td class='izq'>", et, "</td>", paste(cel, collapse = ""), "</tr>")
  }
  cuerpo <- character()
  for (b in niveles_bio) {
    g <- t[t$Bio == b, ]
    cuerpo <- c(
      cuerpo,
      fila_html(en(b), colSums(g[, nums]), paste0("subtotal s-", match(b, names(COL_BIO))), b)
    )
    for (i in seq_len(nrow(g))) {
      cuerpo <- c(
        cuerpo,
        fila_html(paste0("&ensp;", en(g$Fila[i])), as.numeric(g[i, nums]), "", b)
      )
    }
  }
  resto <- t[t$Bio == "No aplica", ]
  for (i in seq_len(nrow(resto))) {
    cuerpo <- c(cuerpo, fila_html(en(resto$Fila[i]), as.numeric(resto[i, nums]), ""))
  }
  cuerpo <- c(
    cuerpo,
    fila_html(
      if (is.null(va)) "Total supply" else "Total use",
      colSums(t[, nums]), "total"
    )
  )
  if (!is.null(va)) {
    v <- va$v[match(COLS_ACT, va$Col)]
    v[is.na(v)] <- 0
    vv <- c(v, rep(NA, length(otras)), sum(v))
    cuerpo <- c(cuerpo, fila_html("Gross value added", vv, "total"))
  }
  html_salida(paste0(
    "<table class='cou bio'><thead>", cab1, cab2, "</thead><tbody>",
    paste(cuerpo, collapse = ""), "</tbody></table>"
  ))
}

cuadro_va_act <- function(v) {
  o <- match(names(COL_BIO), v$Bio)
  v <- v[o, ]
  cols <- c("h-bio", "h-ext", "h-nob")
  fila <- function(et, x, cl = "", f = celda) {
    paste0(
      "<tr class='", cl, "'><td class='izq'>", et, "</td>",
      paste0("<td>", f(x), "</td>", collapse = ""), "<td>", f(sum(x)), "</td></tr>"
    )
  }
  html_salida(paste0(
    "<table class='cou grande'><thead><tr><th class='izq'>Activities</th>",
    paste0("<th class='", cols, "'>", en(v$Bio), "</th>", collapse = ""),
    "<th>Total</th></tr></thead><tbody>",
    fila("(+) Gross output", v$Producción),
    fila("(−) Intermediate consumption", v$`Consumo intermedio`),
    fila("(=) Gross value added", v$`Valor agregado`, "total"),
    fila("Share", v$pct_va, "subtotal", function(x) pct(x)),
    "</tbody></table>"
  ))
}

cuadro_va_ci <- function(t) {
  ind <- function(et, x, cl = "", f = celda, tot = sum(x)) {
    paste0(
      "<tr class='", cl, "'><td class='izq'>", et, "</td>",
      paste0("<td>", f(x), "</td>", collapse = ""), "<td>", f(tot), "</td></tr>"
    )
  }
  html_salida(paste0(
    "<table class='cou grande'><thead><tr><th class='izq'></th>",
    paste0("<th>", t$Seccion, "<br>", en(t$Nombre), "</th>", collapse = ""),
    "<th>Total</th></tr></thead><tbody>",
    ind("Intermediate consumption", t$ci),
    ind("Of which, bioeconomy inputs", t$ci_bio),
    ind("Bioeconomy share of intermediate consumption", t$pct_bio, "subtotal", function(x) pct(x), sum(t$ci_bio) / sum(t$ci)),
    ind("Gross value added", t$va),
    ind("Bioeconomy value added by intermediate consumption", t$va_bio, "total"),
    ind("Share of section value added", t$va_bio / t$va, "", function(x) pct(x), sum(t$va_bio) / sum(t$va)),
    "</tbody></table>"
  ))
}

# Multipliers
# ---------------
nombre_actividad <- function(x, largo = 70) {
  y <- x |>
    str_replace_all("\\b\\d{2,5}\\s*-\\s*", "") |>
    str_squish()
  y <- str_split_fixed(y, "\\. ", 2)[, 1]
  str_trunc(y, largo, ellipsis = "...")
}

lista_mult <- function(m, grupos, desde = 1, hasta = Inf) {
  d <- m |> filter(Grupo %in% grupos) |> arrange(Grupo, desc(m_total))
  salida <- character()
  for (g in grupos) {
    dd <- d |> filter(Grupo == g)
    medio <- mean(dd$m_total)
    dd <- dd |> slice(desde:min(hasta, nrow(dd)))
    salida <- c(
      salida,
      paste0("<tr class='subtotal s-1'><td colspan='2' class='izq'>", en(g), "</td><td>", num(medio, 2), "</td></tr>"),
      paste0(
        "<tr><td class='sec'>", dd$Seccion, "</td><td class='izq'>", str_trunc(unname(english$activities[dd$Código]), 72),
        "</td><td>", num(dd$m_total, 2), "</td></tr>"
      )
    )
  }
  html_salida(paste0("<table class='cou lista'><tbody>", paste(salida, collapse = ""), "</tbody></table>"))
}

cuadro_grupos_va <- function(m) {
  g <- m |>
    group_by(Grupo) |>
    summarise(n = n(), va = sum(va), .groups = "drop") |>
    mutate(p = va / sum(va))
  filas <- paste0(
    "<tr><td class='izq'>", en(g$Grupo), "</td><td>", g$n, "</td><td>", celda(g$va), "</td><td>", pct(g$p), "</td></tr>",
    collapse = ""
  )
  html_salida(paste0(
    "<table class='cou grande'><thead><tr><th class='izq'>Input use group</th><th>Activities</th><th>Gross value added</th><th>Share</th></tr></thead><tbody>",
    filas,
    "<tr class='total'><td class='izq'>Total</td><td>", sum(g$n), "</td><td>", celda(sum(g$va)), "</td><td>100.0%</td></tr></tbody></table>"
  ))
}

# Simple tables
# --------------
tabla_simple <- function(d, clase = "cou", izq = 1) {
  cab <- paste0(
    "<th class='", ifelse(seq_along(d) <= izq, "izq", ""), "'>", en(names(d)), "</th>",
    collapse = ""
  )
  cuerpo <- apply(as.matrix(d), 1, function(f) {
    paste0(
      "<tr>",
      paste0("<td class='", ifelse(seq_along(f) <= izq, "izq", ""), "'>", en(f), "</td>", collapse = ""),
      "</tr>"
    )
  })
  html_salida(paste0(
    "<table class='", clase, "'><thead><tr>", cab, "</tr></thead><tbody>",
    paste(cuerpo, collapse = ""), "</tbody></table>"
  ))
}

# Graphics
# --------
tema_bio <- function(base = 15) {
  theme_minimal(base_size = base) +
    theme(
      text = element_text(color = TINTA),
      axis.text = element_text(color = TINTA2),
      axis.title = element_text(color = TINTA2, size = rel(0.85)),
      panel.grid.major.y = element_line(color = REJILLA, linewidth = 0.4),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", color = TINTA, hjust = 0),
      legend.position = "top",
      legend.title = element_blank(),
      legend.justification = "left",
      plot.background = element_rect(fill = "transparent", color = NA),
      panel.background = element_rect(fill = "transparent", color = NA),
      plot.margin = margin(4, 8, 4, 4)
    )
}

orden_comp <- c(
  "Producción", "Consumo intermedio", "Importaciones", "Exportaciones",
  "Impuestos menos subvenciones", "Consumo final", "Formación bruta de capital"
)

# Years of series
anios_de <- function(d) sort(unique(d$Año))

g_participacion <- function(series, a = max(series$Año), base = 15) {
  d <- series |>
    filter(Año == a) |>
    mutate(
      Componente = factor(Componente, levels = rev(orden_comp)),
      Bio = factor(Bio, levels = rev(names(COL_BIO)))
    )
  ggplot(d, aes(pct, Componente, fill = Bio)) +
    geom_col(width = 0.72, color = "white", linewidth = 0.6) +
    geom_text(
      aes(label = ifelse(pct > 0.035, pct(pct, 1), "")),
      position = position_stack(vjust = 0.5),
      color = "white", size = base * 0.26, fontface = "bold"
    ) +
    scale_fill_manual(values = COL_BIO, breaks = names(COL_BIO), labels = en) +
    scale_x_continuous(labels = NULL, expand = c(0, 0)) +
    scale_y_discrete(labels = en) +
    labs(x = NULL, y = NULL) +
    tema_bio(base) +
    theme(panel.grid = element_blank(), axis.text.y = element_text(color = TINTA))
}

g_series <- function(series, base = 13) {
  d <- series |>
    filter(Componente != "Impuestos menos subvenciones") |>
    mutate(
      Componente = factor(Componente, levels = orden_comp),
      Bio = factor(Bio, levels = names(COL_BIO))
    )
  ggplot(d, aes(Año, pct, color = Bio)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2.4) +
    ggrepel::geom_text_repel(
      data = \(x) filter(x, Año %in% range(x$Año)),
      aes(label = pct(pct, 1)),
      size = base * 0.23, show.legend = FALSE, color = TINTA,
      direction = "y", nudge_y = 0.06, min.segment.length = Inf,
      box.padding = 0.15, seed = 1
    ) +
    facet_wrap(~Componente, ncol = 3, labeller = as_labeller(en)) +
    scale_color_manual(values = COL_BIO, labels = en) +
    scale_x_continuous(breaks = anios_de(series), labels = \(x) paste0("'", substr(x, 3, 4)), expand = expansion(mult = 0.12)) +
    scale_y_continuous(
      labels = \(x) paste0(round(100 * x), "%"),
      limits = c(0, 1),
      breaks = c(0, 0.5, 1)
    ) +
    labs(x = NULL, y = NULL) +
    tema_bio(base)
}

g_tasas <- function(tasas, base = 15) {
  d <- tasas |> mutate(Bio = factor(Bio, levels = names(COL_BIO)))
  ggplot(d, aes(Año, tasa, color = Bio)) +
    geom_line(linewidth = 1.1) +
    geom_point(size = 3) +
    geom_text(aes(label = pct(tasa, 1)), vjust = -1, size = base * 0.26, show.legend = FALSE, color = TINTA) +
    scale_color_manual(values = COL_BIO, labels = en) +
    scale_x_continuous(breaks = anios_de(tasas), expand = expansion(mult = 0.08)) +
    scale_y_continuous(labels = \(x) paste0(round(100 * x), "%"), limits = c(0, 0.22)) +
    labs(x = NULL, y = "Net taxes / gross output") +
    tema_bio(base)
}

# Bioeconomic added value by both methods
g_medidas <- function(medidas, base = 15, tam = 4) {
  medidas |>
    select(Año, `Método de actividades` = apriori_bio, `Método del consumo intermedio` = via_ci) |>
    pivot_longer(-Año, names_to = "Medida", values_to = "v") |>
    ggplot(aes(Año, v, color = Medida)) +
    geom_line(linewidth = 1.1) +
    geom_point(size = 3) +
    geom_text(aes(label = pct(v), vjust = ifelse(v >= ave(v, Año, FUN = max), -1, 1.9)),
              size = tam, show.legend = FALSE, color = TINTA) +
    scale_color_manual(values = c("Método de actividades" = "#0F7B5F", "Método del consumo intermedio" = "#C27C0E"), labels = en) +
    scale_x_continuous(breaks = anios_de(medidas), expand = expansion(mult = 0.08)) +
    scale_y_continuous(labels = \(x) paste0(round(100 * x), "%"), limits = c(0, 0.18)) +
    labs(x = NULL, y = "Share of value added") +
    tema_bio(base)
}

# Commercial balance by product condition, as % GDP
g_saldo <- function(comercio, base = 15, tam = 4.2) {
  d <- comercio |> mutate(Bio = factor(Bio, levels = names(COL_BIO)))
  ggplot(d, aes(Año, saldo_pib, color = Bio)) +
    geom_hline(yintercept = 0, color = TINTA2, linewidth = 0.5) +
    geom_line(linewidth = 1.1) +
    geom_point(size = 3) +
    geom_text(aes(label = pct(saldo_pib), vjust = ifelse(saldo_pib > 0, -1, 1.9)),
              size = tam, show.legend = FALSE, color = TINTA) +
    scale_color_manual(values = COL_BIO, labels = en) +
    scale_x_continuous(breaks = anios_de(comercio), expand = expansion(mult = 0.08)) +
    scale_y_continuous(labels = \(x) paste0(round(100 * x), "%"), expand = expansion(mult = 0.15)) +
    labs(x = NULL, y = "Exports less imports / GDP") +
    tema_bio(base)
}

# Composition of bio-economic exports: the products with the most
# export in the year of analysis and the rest
g_export_comp <- function(export_bio, n = 5, base = 15, tam = 4) {
  ult <- max(export_bio$Año)
  top <- export_bio |> filter(Año == ult, rango <= n) |> arrange(rango)
  nombres <- str_trunc(unname(english$products[top$Código]), 38)
  nombres[top$Código == "217/218"] <- "Oilcake and cotton linters"
  d <- export_bio |>
    mutate(Producto = if_else(Código %in% top$Código, nombres[match(Código, top$Código)], "Other products")) |>
    group_by(Año, Producto) |>
    summarise(p = sum(p), .groups = "drop") |>
    mutate(Producto = factor(Producto, levels = rev(c(nombres, "Other products"))))
  pal <- c(colorRampPalette(c("#0B4A3A", "#7FC4A8"))(n), "#B9C3BF")
  names(pal) <- c(nombres, "Other products")
  ggplot(d, aes(factor(Año), p, fill = Producto)) +
    geom_col(width = 0.72, color = "white", linewidth = 0.5) +
    geom_text(aes(label = ifelse(p > 0.045, pct(p, 0), "")),
              position = position_stack(vjust = 0.5), color = "white", size = tam, fontface = "bold") +
    scale_fill_manual(values = pal, breaks = names(pal)) +
    scale_y_continuous(labels = NULL, expand = c(0, 0)) +
    labs(x = NULL, y = NULL) +
    tema_bio(base) +
    theme(panel.grid = element_blank(), legend.position = "right", legend.justification = "center")
}

g_barras <- function(d, x, y, fill = "Bio", etq = NULL, base = 15, leyenda = TRUE) {
  etq <- etq %||% x
  ggplot(d, aes(.data[[x]], .data[[y]], fill = .data[[fill]])) +
    geom_col(width = 0.72) +
    geom_text(
      aes(label = .data[[etq]]),
      hjust = -0.08, size = base * 0.26, color = TINTA
    ) +
    scale_fill_manual(values = COL_BIO, labels = en) +
    scale_x_continuous(labels = NULL, expand = expansion(mult = c(0, 0.2))) +
    labs(x = NULL, y = NULL) +
    tema_bio(base) +
    theme(
      panel.grid = element_blank(),
      axis.text.y = element_text(color = TINTA),
      legend.position = if (leyenda) "top" else "none"
    )
}

g_balanza <- function(prod, base = 15) {
  d <- prod |>
    group_by(Bio) |>
    summarise(Exportaciones = sum(Exportaciones), Importaciones = sum(Importaciones), .groups = "drop") |>
    mutate(Saldo = Exportaciones - Importaciones, Bio = factor(Bio, levels = rev(names(COL_BIO))))
  ggplot(d, aes(Saldo, Bio, fill = Bio)) +
    geom_col(width = 0.6) +
    geom_vline(xintercept = 0, color = TINTA2, linewidth = 0.5) +
    geom_text(
      aes(label = num(Saldo), hjust = ifelse(Saldo > 0, -0.1, 1.1)),
      size = base * 0.3, color = TINTA, fontface = "bold"
    ) +
    scale_fill_manual(values = COL_BIO, labels = en) +
    scale_x_continuous(labels = NULL, expand = expansion(mult = 0.22)) +
    scale_y_discrete(labels = en) +
    labs(x = NULL, y = NULL) +
    tema_bio(base) +
    theme(legend.position = "none", panel.grid = element_blank(), axis.text.y = element_text(color = TINTA))
}

g_insumos <- function(scn, a, codigos, base = 15) {
  d <- scn |>
    filter(
      Año == a, Componente == "Consumo intermedio",
      `Código Clasificación Actividades` %in% names(codigos),
      `Bioeconomía Productos` %in% names(COL_BIO)
    ) |>
    mutate(Actividad = unname(codigos[`Código Clasificación Actividades`])) |>
    group_by(Actividad, Bio = `Bioeconomía Productos`) |>
    summarise(v = sum(Valor), .groups = "drop") |>
    group_by(Actividad) |>
    mutate(p = v / sum(v)) |>
    ungroup()
  orden <- d |> filter(Bio == B_BIO) |> arrange(p) |> pull(Actividad)
  d <- d |>
    mutate(
      Actividad = factor(Actividad, levels = orden),
      Bio = factor(Bio, levels = rev(names(COL_BIO)))
    )
  ggplot(d, aes(p, Actividad, fill = Bio)) +
    geom_col(width = 0.7, color = "white", linewidth = 0.6) +
    geom_text(
      aes(label = ifelse(p > 0.04, pct(p), "")),
      position = position_stack(vjust = 0.5),
      color = "white", fontface = "bold", size = base * 0.27
    ) +
    scale_fill_manual(values = COL_BIO, breaks = names(COL_BIO), labels = en) +
    scale_x_continuous(labels = NULL, expand = c(0, 0)) +
    scale_y_discrete(labels = en) +
    labs(x = NULL, y = NULL) +
    tema_bio(base) +
    theme(panel.grid = element_blank(), axis.text.y = element_text(color = TINTA))
}

# Questions with answers that appear one by one
qa <- function(preguntas, respuestas, negativas = integer()) {
  filas <- vapply(seq_along(preguntas), function(i) {
    paste0(
      "<div class='q fragment'>", i, ". ", preguntas[i], "</div>",
      "<div class='a fragment", if (i %in% negativas) " neg", "'>", respuestas[i], "</div>"
    )
  }, "")
  html_salida(paste0(
    "<div class='qa'><div class='cab'>Question</div><div class='cab'>Answer</div>",
    paste(filas, collapse = ""), "</div>"
  ))
}

# Teaching film of lookups: flat base + lookups = classified base
# -----------------------------------------------------------------------
# It takes four real SUT cells of the year `a` and shows how lookups,
# one line per code with its validity, they add the category.
pill <- function(cat) {
  k <- match(cat, niveles_bio)
  paste0("<span class='pill p", k, "'>", en(cat), "</span>")
}
pill_corta <- function(cat) {
  k <- match(cat, niveles_bio)
  paste0("<span class='pill p", k, "'>", c("Bio", "Partial", "Outside")[k], "</span>")
}
lamina_lookup <- function(scn, a,
                          celdas = list(c("011", "011/014"), c("211", "552"),
                                        c("346", "011/014"), c("651/652", "61"))) {
  lk_p <- readxl::read_excel("data/config/arg_lookups.xlsx", "productos")
  lk_a <- readxl::read_excel("data/config/arg_lookups.xlsx", "actividades")
  d <- scn |> filter(Año == a, Cuadro != "Valor Agregado", `Tipo fila` == "Producto", `Tipo columna` == "Actividad")
  filas <- lapply(celdas, \(x) d |> filter(`Código fila` == x[1], `Código columna` == x[2]) |> slice_max(Valor, n = 1))
  f <- bind_rows(filas)
  vig <- \(de, ha) ifelse(is.na(ha), de, paste0(de, "–", ha))
  td <- \(x, cl = "") paste0("<td class='", cl, "'>", x, "</td>")
  tabla <- \(cab, filas, cl = "") paste0(
    "<table class='lk-tab ", cl, "'><thead><tr>", paste0("<th>", en(cab), "</th>", collapse = ""),
    "</tr></thead><tbody>", paste(filas, collapse = ""), "</tbody></table>"
  )
  base <- tabla(
    c("Año", "Cuadro", "Fila", "Columna", "Valor"),
    paste0("<tr>", td(f$Año), td(en(f$Cuadro)), td(f$`Código fila`, "cod"), td(f$`Código columna`, "cod"), td(num(f$Valor), "num"), "</tr>")
  )
  p <- lk_p |> filter(`Código Nomenclatura Local de Productos` %in% f$`Código fila`) |>
    arrange(match(`Código Nomenclatura Local de Productos`, f$`Código fila`))
  ac <- lk_a |> filter(`Código Clasificación Actividades` %in% f$`Código columna`) |>
    arrange(match(`Código Clasificación Actividades`, unique(f$`Código columna`)))
  cat_p <- niveles_bio[as.integer(p$`Código Bioeconomía Productos`)]
  cat_a <- niveles_bio[as.integer(ac$`Código Bioeconomía Actividades`)]
  lk1 <- tabla(
    c("Producto", "Desde", "Categoría"),
    paste0("<tr>", td(p$`Código Nomenclatura Local de Productos`, "cod"),
           td(vig(p$Desde, p$Hasta), ifelse(p$Desde > min(lk_p$Desde), "vig nuevo", "vig")), td(pill(cat_p)), "</tr>")
  )
  lk2 <- tabla(
    c("Actividad", "Desde", "Categoría"),
    paste0("<tr>", td(ac$`Código Clasificación Actividades`, "cod"), td(vig(ac$Desde, ac$Hasta), "vig"), td(pill(cat_a)), "</tr>")
  )
  res <- tabla(
    c("Cuadro", "Producto", "Product category", "Actividad", "Activity category", "Valor"),
    paste0("<tr>", td(en(f$Componente)), td(str_trunc(unname(english$products[f$`Código fila`]), 42)), td(pill(f$`Bioeconomía Productos`)),
           td(str_trunc(unname(english$activities[f$`Código columna`]), 42)), td(pill(f$`Bioeconomía Actividades`)), td(num(f$Valor), "num"), "</tr>"),
    "ancha"
  )
  html_salida(paste0(
    "<div class='lk'>",
    "<div class='lk-paso'><div class='lk-t'><b>1</b> Flat table with INDEC codes</div>", base, "</div>",
    "<div class='lk-op'>+</div>",
    "<div class='lk-paso'><div class='lk-t'><b>2</b> Lookups with one row per code</div><div class='lk-dos'>", lk1, lk2, "</div></div>",
    "<div class='lk-op lk-igual'>=</div>",
    "<div class='lk-paso lk-res'><div class='lk-t'><b>3</b> Classified data joined by code and year</div>", res, "</div>",
    "</div>"
  ))
}

# Shiny Tool
# --------------------
URL_HERRAMIENTA <- Sys.getenv("WORKSHOP_TOOL_URL", unset = yaml::read_yaml("_quarto.yml")[["workshop-tool-url"]])

# Link to the tool with a scenario: changes = list(p = c(cod = cat), a = c (cod = Cat)
enlace_herramienta <- function(tab = "Reclasificar", p = NULL, a = NULL, anio = NULL) {
  cod <- function(x) if (length(x)) utils::URLencode(paste0(names(x), ":", match(x, niveles_bio), collapse = ","), reserved = TRUE)
  q <- c(tab = utils::URLencode(tab, reserved = TRUE), anio = anio, p = cod(p), a = cod(a))
  paste0(URL_HERRAMIENTA, "?", paste0(names(q), "=", q, collapse = "&"))
}

# Stage: each activity takes the category of its main product in the year `a`
regla_producto_principal <- function(scn, a) {
  pp <- scn |>
    filter(Año == a, Componente == "Producción", `Tipo fila` == "Producto") |>
    group_by(Código = `Código columna`) |>
    mutate(sh = Valor / sum(Valor)) |>
    slice_max(Valor, n = 1, with_ties = FALSE) |>
    ungroup() |>
    filter(`Bioeconomía Actividades` != `Bioeconomía Productos`) |>
    transmute(Código, Actividad = `Descripción Actividades`, Antes = `Bioeconomía Actividades`,
              product_code = `Código fila`, Ahora = `Bioeconomía Productos`, sh)
  nuevo <- setNames(pp$Ahora, pp$Código)
  va <- scn |>
    filter(Componente == "Valor agregado") |>
    mutate(b1 = coalesce(unname(nuevo[`Código columna`]), `Bioeconomía Actividades`)) |>
    group_by(Año) |>
    summarise(
      across(c(), sum),
      bio0 = sum(Valor[`Bioeconomía Actividades` == B_BIO]) / sum(Valor), bio1 = sum(Valor[b1 == B_BIO]) / sum(Valor),
      par0 = sum(Valor[`Bioeconomía Actividades` == B_PAR]) / sum(Valor), par1 = sum(Valor[b1 == B_PAR]) / sum(Valor),
      .groups = "drop"
    )
  list(tabla = pp, va = va, url = enlace_herramienta(a = nuevo, anio = a))
}
