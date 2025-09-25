# Culinary Collection Dashboard

Interactive Shiny dashboard for exploring hundreds of Allrecipes dishes with rich nutritional summaries, recipe timings, and imagery. The app combines the TidyTuesday 2025 cuisine dataset with scraped image URLs, then presents the results in a responsive `reactable` table with detailed drill-downs.

[Launch the live app](https://deepalikank.shinyapps.io/table_2025/).

## Features
- Search across recipe name, author, and country with instant debounced filtering.
- Filter recipes by country and view aggregate counts in a hero header.
- Inspect nutritional breakdowns, macro distribution bars, and serving information in expandable rows.
- Preview recipe photos alongside publication metadata and jump straight to the source on Allrecipes.
- Polished Bootstrap 5 styling with a custom Cosmo-derived theme and Font Awesome icons.

## Data Sources
- Base data: [TidyTuesday 2025-09-16 cuisines.csv](https://github.com/rfordatascience/tidytuesday) (Allrecipes corpus with nutrition and timing metadata).
- Image enrichment: `image_extraction/all_recipies.R` downloads photo URLs from the recipe pages and writes `cuisines_with_images.csv`.
- Startup cache: `cuisines_with_images_1000.rds` stores the first 1,000 enriched rows for fast local and shinyapps.io load times; the CSV fallback is used if the RDS file is missing.

## Getting Started
1. Install R (4.3 or newer recommended) and the RStudio IDE or another R environment.
2. Install the required packages:
   ```r
   install.packages(c(
     "shiny", "bslib", "readr", "dplyr", "stringr", "lubridate",
     "glue", "htmltools", "reactable", "scales", "fontawesome",
     "htmlwidgets"
   ))
   ```
3. Clone or download this repository and set your working directory to the project root.
4. Launch the app:
   ```r
   shiny::runApp()
   ```
   The app reads `cuisines_with_images_1000.rds` by default; delete the file to rebuild the cache from the CSV on first run.

## Regenerating Image URLs (optional)
If the CSV cache is out of date, run the scraper script (requires network access and respect for Allrecipes rate limits):
```r
source("image_extraction/all_recipies.R")
```
This will fetch the latest data, attach image URLs, and overwrite `cuisines_with_images.csv`. Restart the Shiny app afterward to refresh the display.

## Project Layout
```
app.R                      # Main Shiny application (UI + server)
cuisines_with_images*.rds  # Cached datasets for fast startup
cuisines_with_images.csv   # Enriched CSV with image URLs
image_extraction/          # Scraper script for grabbing recipe photos
www/theme.css              # Compiled styling served to the browser
www/theme.scss             # Source styles (Bootstrap-aware SCSS)
```

## Styling
Custom theming leverages `bslib::bs_theme()` (Bootswatch Cosmo) plus handcrafted CSS in `www/theme.css`. To tweak visuals, edit `www/theme.scss`, compile it to CSS, and reload the app. The layout is optimized for responsive filters, a hero banner, macro bars, and detail cards.

## Deployment
The `rsconnect/` directory contains metadata for deployment to shinyapps.io. To publish with `rsconnect`, authenticate once and run:
```r
rsconnect::deployApp()
```
Ensure your account has access to the necessary packages and outbound network for initial data caching.

## License
No license file has been provided. Add one before distributing the code publicly.
