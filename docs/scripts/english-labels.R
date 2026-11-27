# English display labels for the local classification and SUT terminology.
# The workbook remains the source for the local classifications and their labels.
read_english_labels <- function(workbook) {
  read_sheet <- function(sheet) readxl::read_excel(workbook, sheet, col_types = "text")
  products <- read_sheet("productos")
  activities <- read_sheet("actividades")
  categories <- read_sheet("categorias")
  special <- read_sheet("filas_especiales")
  list(
    products = setNames(products$`Product label (English)`, products$`Código Nomenclatura Local de Productos`),
    activities = setNames(activities$`Activity label (English)`, activities$`Código Clasificación Actividades`),
    special = setNames(special$`Special row label (English)`, special$`Código fila`),
    terms = c(
      setNames(categories$`Category (English)`, categories$Categoría),
      setNames(products$`Product group (English)`, products$`CPC Grupos`),
      setNames(activities$`Compact ISIC group (English)`, activities$`CIIU Compacto Descripción`),
      setNames(activities$`Aggregated sector (English)`, activities$`Sector agregado`)
    )
  )
}

english_terms <- c(
  "Oferta" = "Supply", "Utilización" = "Use", "Valor Agregado" = "Value added",
  "Producción" = "Output", "Consumo intermedio" = "Intermediate consumption",
  "Importaciones" = "Imports", "Exportaciones" = "Exports",
  "Impuestos menos subvenciones" = "Taxes less subsidies", "Consumo final" = "Final consumption",
  "Formación bruta de capital" = "Gross capital formation", "Valor agregado" = "Value added",
  "Ajuste CIF/FOB" = "CIF/FOB adjustment", "Márgenes de distribución" = "Distribution margins",
  "Compras directas" = "Direct purchases", "Valor agregado bruto" = "Gross value added", "No aplica" = "Not applicable",
  "Producto" = "Product", "Actividad" = "Activity", "Transacción" = "Transaction",
  "Productos" = "Products", "Actividades" = "Activities", "Año" = "Year", "Cuadro" = "Table",
  "Componente" = "Component", "Fila" = "Row", "Columna" = "Column", "Valor" = "Value", "Categoría" = "Category",
  "Código" = "Code", "Desde" = "From", "Nombre" = "Name", "Seccion" = "Section",
  "Sección CIIU" = "ISIC section", "Grupo" = "Group", "Bio" = "Bioeconomy category",
  "Sector primario" = "Primary sector", "Servicios" = "Services",
  "1. Muy alta" = "1. Very high", "2. Alta" = "2. High", "3. Sobre la mediana" = "3. Above the median",
  "4. Mediana o abajo" = "4. At or below the median", "Participación en" = "Share of",
  "Tasa impositiva implícita" = "Implicit tax rate", "Impuestos" = "Taxes",
  "Valor agregado (método de actividades)" = "Value added (activity method)",
  "Valor agregado (método del consumo intermedio)" = "Value added (intermediate consumption method)",
  "Saldo comercial (% del PIB)" = "Trade balance (% of GDP)", "Comercio exterior" = "Foreign trade",
  "Método de actividades" = "Activity method", "Método del consumo intermedio" = "Intermediate consumption method",
  "Impuestos netos" = "Net taxes", "Formación de capital" = "Capital formation",
  "VA, método de actividades" = "Value added, activity method",
  "VA, método del consumo intermedio" = "Value added, intermediate consumption method",
  "Indicador" = "Indicator", "Escenario" = "Scenario", "Cambio" = "Change",
  "Antes" = "Before", "Ahora" = "After", "Otros productos" = "Other products",
  "Valor agregado a precios básicos" = "Value added at basic prices", "Corrientes" = "Current",
  "Millones de pesos" = "Millions of pesos", "Miles de pesos" = "Thousands of pesos", "Precios" = "Prices", "Unidades" = "Units",
  "No. Cuadro" = "Table no.", "Tipo fila" = "Row type", "Código fila" = "Row code",
  "Grupo fila" = "Row group", "Tipo columna" = "Column type", "Código columna" = "Column code",
  "Código Nomenclatura Local de Productos" = "Local product code",
  "Nomenclatura Local de Productos" = "Local product description (Spanish)", "Código serie" = "Series code",
  "Bioeconomía Productos" = "Product bioeconomy category", "CPC Grupos Código" = "Product group code",
  "CPC Grupos" = "Product group", "Código Clasificación Actividades" = "Local activity code",
  "Descripción Actividades" = "Local activity description (Spanish)", "Bioeconomía Actividades" = "Activity bioeconomy category",
  "CIIU Secciones" = "ISIC section code", "CIIU Compacto" = "Compact ISIC code",
  "CIIU Compacto Descripción" = "Compact ISIC group", "Sector agregado" = "Aggregated sector",
  "Código Transacciones" = "Transaction code", "Transacciones" = "Transactions"
)

label_en <- function(x, terms) {
  value <- unname(terms[as.character(x)])
  missing <- is.na(value)
  value[missing] <- as.character(x)[missing]
  value
}
