# Load the original bioeconomy category keys and colors from the bilingual lookup workbook.
# Category codes 1, 2, and 3 represent the bioeconomy, partial bioeconomy, and outside
# the bioeconomy. Keep the workbook’s Spanish keys when reading the existing RDS data.

categorias <- readxl::read_excel("data/config/arg_lookups.xlsx", sheet = "categorias", col_types = "text")
niveles_bio <- categorias$Categoría
B_BIO <- niveles_bio[1]
B_PAR <- niveles_bio[2]
B_FUE <- niveles_bio[3]
COL_BIO <- setNames(categorias$Color, niveles_bio)

# Columns of activities of the bioeconomic tables: category  ⁇  sector
COLS_ACT <- c(
  paste(B_BIO, c("A-B Sector primario", "C Manufacturas"), sep = " | "),
  paste(B_PAR, c("C Manufacturas", "D-S Servicios"), sep = " | "),
  paste(B_FUE, c("A-B Sector primario", "C Manufacturas", "D-S Servicios"), sep = " | ")
)
