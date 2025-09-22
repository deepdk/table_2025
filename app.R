# app.R — Shiny + reactable with row expansion
# nolint start
pkgs <- c(
  "shiny",
  "bslib",
  "readr",
  "dplyr",
  "stringr",
  "lubridate",
  "glue",
  "htmltools",
  "reactable",
  "scales",
  "fontawesome",
  "htmlwidgets"
)
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  stop(
    "Required packages missing: ",
    paste(missing, collapse = ", "),
    ". Please install them, e.g. install.packages(missing).",
    call. = FALSE
  )
}
invisible(lapply(pkgs, require, character.only = TRUE))

# ---------- helpers (drop-in) ----------
`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a
}

pill <- function(x) tags$span(class = "dk-pill", x)

prep_ingredients <- function(x, limit = 12) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) {
    return(character())
  }
  val <- x[1]
  if (is.na(val) || !nzchar(val)) {
    return(character())
  }
  parts <- strsplit(val, "\\s*,\\s*")[[1]]
  parts <- parts[nchar(parts) > 0]
  head(parts, limit)
}

stars <- function(r) {
  r <- ifelse(is.na(r), 0, r)
  full <- floor(r)
  frac <- r - full
  half <- as.integer(frac >= .25 & frac < .75)
  empty <- 5 - full - half
  tagList(
    lapply(seq_len(full), \(.) tags$i(class = "fa-solid fa-star dk-star")),
    if (half) tags$i(class = "fa-solid fa-star-half-stroke dk-star"),
    lapply(seq_len(empty), \(.) tags$i(class = "fa-regular fa-star dk-star"))
  )
}

rating_cell <- function(r, n) {
  div(
    class = "d-flex align-items-center gap-1",
    stars(r),
    span(class = "fw-semibold ms-1", sprintf("%.1f", ifelse(is.na(r), 0, r))),
    if (!is.na(n)) {
      span(
        class = "small text-muted",
        paste0("(", format(n, big.mark = ","), ")")
      )
    }
  )
}

macro_bars <- function(f, c, p, cal) {
  vals <- c(f, c, p)
  maxv <- max(1, vals, na.rm = TRUE)
  cols <- c("#1AAE6F", "#E5A900", "#7B68EE")
  bars <- Map(
    function(v, col) {
      h <- 36 * v / maxv
      div(
        class = "dk-mbar",
        style = sprintf("height:%spx;background:%s", round(h, 1), col)
      )
    },
    vals,
    cols
  )
  div(
    class = "d-flex flex-column align-items-start dk-macro",
    div(class = "d-flex align-items-end gap-2", bars),
    div(
      class = "small text-muted mt-1",
      paste0(scales::comma(cal %||% 0), " cal")
    )
  )
}

time_cell <- function(t, p, c) {
  div(
    class = "dk-time",
    div(
      tags$i(class = "fa-regular fa-clock me-1"),
      span(paste0(t %||% 0, "m"))
    ),
    div(
      class = "small text-muted",
      glue::glue("Prep: {p %||% 0}m • Cook: {c %||% 0}m")
    )
  )
}

servings_cell <- function(n) {
  div(tags$i(class = "fa-solid fa-user-group me-2"), n %||% 0) # nolint
}

name_cell <- function(id, name, pub) {
  div(
    a(href = "#", class = "dk-name js-expand", `data-id` = id, name),
    if (!is.na(pub)) {
      div(
        class = "small text-muted",
        paste("Published", format(pub, "%b %d, %Y"))
      )
    }
  )
}

action_btn <- function(id) {
  tags$button(
    class = "btn btn-sm btn-dk js-expand",
    `data-id` = id,
    "View Details"
  )
}


# ---- data ----
load_data <- function() {
  raw <- readr::read_csv("cuisines_with_images.csv", show_col_types = FALSE)
  need <- c(
    "name",
    "country",
    "url",
    "author",
    "date_published",
    "ingredients",
    "calories",
    "fat",
    "carbs",
    "protein",
    "avg_rating",
    "total_ratings",
    "reviews",
    "prep_time",
    "cook_time",
    "total_time",
    "servings",
    "url_image"
  )
  for (nm in need) {
    if (!nm %in% names(raw)) raw[[nm]] <- NA
  }
  raw |>
    mutate(
      id = dplyr::row_number(),
      published = suppressWarnings(lubridate::as_date(date_published)),
      across(
        c(calories, fat, carbs, protein, avg_rating),
        ~ suppressWarnings(as.numeric(.x))
      ),
      across(
        c(total_ratings, reviews, prep_time, cook_time, total_time, servings), # nolint
        ~ suppressWarnings(as.integer(.x))
      ),
      url_image = dplyr::coalesce(url_image, ""), # nolint
      url_image = ifelse(
        url_image == "",
        "https://placehold.co/800x600?text=No+Image",
        url_image
      ),
      search_text = stringr::str_squish(stringr::str_to_lower(paste(
        dplyr::coalesce(name, ""),
        dplyr::coalesce(author, ""),
        dplyr::coalesce(country, "")
      ))),
      ingredients_list = I(lapply(ingredients, prep_ingredients))
    )
}
df_master <- load_data()

# ---- UI ----
ui <- page_fluid(
  theme = bs_theme(
    version = 5,
    bootswatch = "cosmo",
    primary = "#e64500",
    base_font = bslib::font_google("Inter"),
    heading_font = bslib::font_google("Poppins")
  ),
  tags$head(
    fontawesome::fa_html_dependency(),
    tags$link(rel = "stylesheet", href = "theme.css")
  ),
  div(
    class = "dk-hero mb-3",
    div(
      class = "d-flex align-items-center gap-3",
      span(icon("hat-chef"), class = "fs-3"),
      h3("Culinary Collection Dashboard")
    ),
    div(
      class = "sub mt-1",
      HTML(
        "🍴 Explore delicious recipes from around the world with detailed nutritional insights"
      )
    )
  ),

  # Fixed inline filters - using flexbox with proper flex properties
  div(
    class = "dk-filters mb-3",
    div(
      class = "dk-search",
      div(
        class = "input-group",
        span(class = "input-group-text", icon("magnifying-glass")),
        tags$input(
          type = "text",
          class = "form-control",
          id = "search",
          placeholder = "Search recipes or authors...",
          value = ""
        )
      )
    ),
    div(
      class = "dk-country-filter",
      selectInput(
        "country",
        NULL,
        choices = c("All Countries", sort(unique(df_master$country %||% ""))),
        selected = "All Countries",
        width = "100%"
      )
    )
  ),
  reactableOutput("tbl")
)

# ---- SERVER ----

server <- function(input, output, session) {
  # ---- Debounced search (MUST be inside server) ----
  search_deb <- shiny::debounce(reactive(input$search), 300)

  # ---- Filtered data ----
  filtered <- reactive({
    dat <- df_master

    # Country filter
    if (!is.null(input$country) && input$country != "All Countries") {
      dat <- dat[dat$country == input$country, , drop = FALSE]
    }

    # Debounced search across name/author/country
    q <- trimws(search_deb() %||% "")
    if (nzchar(q)) {
      st <- dat$search_text
      st[is.na(st)] <- ""
      m <- grepl(stringr::str_to_lower(q), st, fixed = TRUE)
      dat <- dat[m, , drop = FALSE]
    }
    dat
  })

  # ---- Table render with row expansion ----
  output$tbl <- renderReactable({
    dat <- filtered()

    disp <- dat |>
      dplyr::transmute(
        id,
        name,
        country,
        author,
        rating = avg_rating,
        total_ratings,
        calories,
        fat,
        carbs,
        protein,
        time_prep = prep_time,
        time_cook = cook_time,
        servings,
        Macros = NA_character_,
        Duration = NA_character_,
        Action = NA_character_
      ) |>
      dplyr::select(
        name,
        country,
        author,
        rating,
        Macros,
        Duration,
        servings,
        Action,
        id,
        total_ratings,
        calories,
        fat,
        carbs,
        protein,
        time_prep,
        time_cook
      )

    # Row-details content
    details_content <- function(index) {
      rid <- disp$id[index]
      row_pos <- match(rid, dat$id)
      if (is.na(row_pos)) {
        return(NULL)
      }
      row <- dat[row_pos, , drop = FALSE]

      kcal_f <- 9 * (row$fat %||% 0)
      kcal_c <- 4 * (row$carbs %||% 0)
      kcal_p <- 4 * (row$protein %||% 0)
      tot <- max(1, sum(kcal_f, kcal_c, kcal_p, na.rm = TRUE))
      pf <- 100 * kcal_f / tot
      pc <- 100 * kcal_c / tot
      pp <- 100 * kcal_p / tot

      ing <- row$ingredients_list[[1]]
      if (is.null(ing)) ing <- character()

      div(
        class = "dk-details",
        div(
          class = "row g-3 dk-details-body align-items-start",
          div(
            class = "col-12 col-md-auto dk-details-media",
            div(
              class = "dk-details-img",
              img(
                src = row$url_image,
                class = "img-fluid w-300 h-300 object-fit-cover"
              ),
              div(
                class = "dk-overlay",
                div(class = "dk-title", row$name),
                div(
                  class = "dk-sub",
                  paste(row$country %||% "", "• by", row$author %||% "")
                )
              )
            )
          ),
          div(
            class = "col-12 col-md dk-details-content",
            div(
              class = "dk-details-main",
              rating_cell(row$avg_rating, row$total_ratings),
              div(
                class = "dk-section-title",
                "Nutritional Information (per serving)"
              ),
              div(
                class = "row g-2 mb-3",
                div(
                  class = "col-6 col-xl-3",
                  div(
                    class = "dk-stat dk-stat-calories",
                    div(class = "dk-stat-label", "CALORIES"),
                    div(class = "dk-stat-n", scales::comma(row$calories %||% 0)),
                    div(class = "dk-stat-unit", "kcal")
                  )
                ),
                div(
                  class = "col-6 col-xl-3",
                  div(
                    class = "dk-stat dk-stat-fat",
                    div(class = "dk-stat-label", "FAT"),
                    div(class = "dk-stat-n", row$fat %||% 0),
                    div(class = "dk-stat-unit", "g")
                  )
                ),
                div(
                  class = "col-6 col-xl-3",
                  div(
                    class = "dk-stat dk-stat-carbs",
                    div(class = "dk-stat-label", "CARBS"),
                    div(class = "dk-stat-n", row$carbs %||% 0),
                    div(class = "dk-stat-unit", "g")
                  )
                ),
                div(
                  class = "col-6 col-xl-3",
                  div(
                    class = "dk-stat dk-stat-protein",
                    div(class = "dk-stat-label", "PROTEIN"),
                    div(class = "dk-stat-n", row$protein %||% 0),
                    div(class = "dk-stat-unit", "g")
                  )
                )
              ),
              div(
                class = "mb-3",
                div(class = "fw-semibold mb-1", "Macro Mix"),
                tags$div(
                  class = "progress dk-prog",
                  tags$div(
                    class = "progress-bar dk-fat",
                    role = "progressbar",
                    style = sprintf("width:%0.1f%%", pf)
                  ),
                  tags$div(
                    class = "progress-bar dk-carbs",
                    role = "progressbar",
                    style = sprintf("width:%0.1f%%", pc)
                  ),
                  tags$div(
                    class = "progress-bar dk-protein",
                    role = "progressbar",
                    style = sprintf("width:%0.1f%%", pp)
                  )
                ),
                div(
                  class = "small text-muted mt-1",
                  span(class = "me-3", span(class = "dk-dot dk-fat"), " Fat"),
                  span(class = "me-3", span(class = "dk-dot dk-carbs"), " Carbs"),
                  span(span(class = "dk-dot dk-protein"), " Protein")
                )
              ),
              div(
                class = "row g-3 mb-3",
                div(
                  class = "col-6 col-lg-3",
                  div(
                    class = "dk-timecard",
                    div("Prep"),
                    div(
                      class = "dk-timebig",
                      paste0(row$prep_time %||% 0, " min")
                    )
                  )
                ),
                div(
                  class = "col-6 col-lg-3",
                  div(
                    class = "dk-timecard",
                    div("Cook"),
                    div(
                      class = "dk-timebig",
                      paste0(row$cook_time %||% 0, " min")
                    )
                  )
                ),
                div(
                  class = "col-6 col-lg-3",
                  div(
                    class = "dk-timecard",
                    div("Total"),
                    div(
                      class = "dk-timebig",
                      paste0(row$total_time %||% 0, " min")
                    )
                  )
                ),
                div(
                  class = "col-6 col-lg-3",
                  div(
                    class = "dk-timecard",
                    div("Servings"),
                    div(class = "dk-timebig", row$servings %||% 0)
                  )
                )
              ),
              tags$h6("Ingredients"),
              div(
                class = "dk-ingwrap mb-2",
                lapply(ing, \(x) span(class = "dk-ing", x))
              )
            ),
            div(
              class = "dk-details-footer d-flex justify-content-between align-items-center",
              tags$a(
                href = row$url %||% "#",
                target = "_blank",
                class = "dk-link",
                tags$i(class = "fa-solid fa-arrow-up-right-from-square me-1"),
                "View on Allrecipes"
              ),
              div(
                class = "small text-muted",
                if (!is.na(row$published)) {
                  glue::glue("Published {format(row$published, '%b %d, %Y')}")
                }
              )
            )
          )
        )
      )
    }

    tbl <- reactable(
      disp,
      details = details_content, # row expansion
      defaultPageSize = 12,
      pagination = TRUE,
      searchable = FALSE,
      filterable = FALSE,
      highlight = TRUE,
      bordered = FALSE,
      outlined = FALSE,
      defaultColDef = colDef(headerClass = "dk-head", align = "left"),
      columns = list(
        # hide helpers
        id = colDef(show = FALSE),
        total_ratings = colDef(show = FALSE),
        calories = colDef(show = FALSE),
        fat = colDef(show = FALSE),
        carbs = colDef(show = FALSE),
        protein = colDef(show = FALSE),
        time_prep = colDef(show = FALSE),
        time_cook = colDef(show = FALSE),
        name = colDef(
          name = htmltools::HTML("Recipe"),
          minWidth = 280,
          html = TRUE,
          cell = function(value, index) {
            row <- disp[index, ]
            pub <- df_master$published[df_master$id == row$id][1]
            div(
              a(
                href = "#",
                class = "dk-name js-expand",
                `data-id` = row$id,
                value
              ),
              if (!is.na(pub)) {
                div(
                  class = "small text-muted",
                  paste("Published", format(pub, "%b %d, %Y"))
                )
              }
            )
          }
        ),
        country = colDef(
          name = htmltools::HTML("Country"),
          html = TRUE,
          minWidth = 110,
          cell = \(v) pill(v)
        ),
        author = colDef(name = htmltools::HTML("Author"), minWidth = 140),
        rating = colDef(
          name = htmltools::HTML("Rating"),
          html = TRUE,
          minWidth = 180,
          cell = \(v, i) rating_cell(v, disp$total_ratings[i])
        ),
        Macros = colDef(
          name = htmltools::HTML("Macros"),
          html = TRUE,
          minWidth = 160,
          cell = \(v, i) {
            macro_bars(
              disp$fat[i],
              disp$carbs[i],
              disp$protein[i],
              disp$calories[i]
            )
          }
        ),
        Duration = colDef(
          name = htmltools::HTML("Duration"),
          html = TRUE,
          minWidth = 140,
          cell = \(v, i) time_cell(
            df_master$total_time[df_master$id == disp$id[i]][1],
            disp$time_prep[i],
            disp$time_cook[i]
          )
        ),
        servings = colDef(
          name = htmltools::HTML("Servings"),
          html = TRUE,
          minWidth = 110,
          cell = \(v) servings_cell(v)
        ),
        Action = colDef(
          name = "Actions",
          html = TRUE,
          minWidth = 130,
          cell = \(v, i) {
            tags$button(
              class = "btn btn-sm btn-dk js-expand",
              `data-id` = disp$id[i],
              "View Details"
            )
          }
        )
      ),
      theme = reactableTheme( # nolint
        borderColor = "#f1e8d7",
        highlightColor = "#fff7ec",
        cellPadding = "10px 12px",
        headerStyle = list(
          background = "#FFF6E8",
          borderColor = "#f1e8d7",
          fontWeight = 600,
          color = "#5c3d2e"
        )
      )
    )

    # FIXED: Use event delegation to ensure clicks work after table updates/filtering
    htmlwidgets::onRender(
      tbl,
      "
      function(el, x) {
        // Use event delegation on document to catch clicks even after table re-renders
        if (!document._reactableClickHandlerAdded) {
          document.addEventListener('click', function(ev) {
            var t = ev.target.closest('.js-expand');
            if (!t) return;

            // Make sure the clicked element is within a reactable
            var reactableEl = t.closest('.reactable');
            if (!reactableEl) return;

            ev.preventDefault();
            var group = t.closest('.rt-tr-group');
            if (!group) return;

            var btn = group.querySelector('button[aria-label=\"Toggle details\"], .rt-expander button, .rt-expander-button');
            if (btn) btn.click();
          });
          document._reactableClickHandlerAdded = true;
        }
      }
    "
    )
  })
}

shinyApp(ui, server)
# nolint end
