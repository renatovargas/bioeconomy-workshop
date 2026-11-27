workshop_about <- function(regional_cover, costa_rica_cover) {
  tags <- htmltools::tags

  publication <- function(cover, title, year, description, url) {
    tags$article(
      class = "card rounded-3 shadow-sm",
      tags$div(
        class = "card-body d-flex align-items-start gap-3",
        tags$img(
          src = cover, alt = "", width = 320, loading = "lazy",
          class = "rounded-1 flex-shrink-0", style = "width: 30%; max-width: 8rem; height: auto;"
        ),
        tags$div(
          tags$p(class = "small text-body-secondary mb-2", paste("ECLAC", year, "In Spanish", sep = " · ")),
          tags$h3(
            class = "h5 mt-0 mb-2",
            tags$a(class = "stretched-link", href = url, target = "_blank", rel = "noopener", title)
          ),
          tags$p(class = "mb-0", description)
        )
      )
    )
  }

  tags$div(
    class = "mx-auto mb-5", style = "max-width: 64rem;",
    tags$section(
      class = "rounded-3 bg-body-tertiary border p-4 mb-4",
      tags$h2(class = "border-0 mt-0 mb-2", "Renato Vargas"),
      tags$p(
        style = "max-width: 70ch;",
        paste(
          "Renato Vargas is an independent economist, data scientist, and technical writer.",
          "He uses R and Python to help organizations analyze economic, environmental, and social issues.",
          "His work on national accounts includes co-authoring ECLAC studies that developed and applied",
          "methods for measuring the bioeconomy in Costa Rica and across 13 Latin American and Caribbean countries."
        )
      ),
      tags$div(
        class = "d-flex flex-wrap gap-2",
        tags$a(
          class = "btn btn-primary", href = "https://www.linkedin.com/in/revargas/",
          target = "_blank", rel = "noopener", "Contact on LinkedIn"
        ),
        tags$a(
          class = "btn btn-outline-primary", href = "https://renatovargas.com/",
          target = "_blank", rel = "noopener", "renatovargas.com"
        )
      )
    ),
    tags$section(
      tags$h2(class = "h4 mb-3", "ECLAC publications"),
      tags$div(
        style = "display: grid; grid-template-columns: repeat(auto-fit, minmax(min(100%, 22rem), 1fr)); gap: 1rem;",
        publication(
          regional_cover,
          "Bioeconomy satellite accounts for 13 Latin American and Caribbean countries",
          2023, "The accounting method and comparative results for 13 countries.",
          "https://www.cepal.org/es/publicaciones/68683-cuentas-satelite-bioeconomia-13-paises-america-latina-caribe-metodologia"
        ),
        publication(
          costa_rica_cover,
          "Bioeconomy satellite account for Costa Rica",
          2022, "A methodological proposal and its application to Costa Rica’s supply and use tables.",
          "https://www.cepal.org/es/publicaciones/48641-cuenta-satelite-bioeconomia-costa-rica-propuesta-metodologica-aplicacion"
        )
      )
    )
  )
}
