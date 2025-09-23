library(tidyverse)
library(dplyr)
library(purrr)
library(rvest)
library(httr)
library(stringr)
library(tibble)

cuisines <- read_csv("https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-09-16/cuisines.csv")



get_image_url <- function(recipe_url) {
  Sys.sleep(0.1)

  cat("Processing URL:", recipe_url, "\n") # To show progress

  tryCatch(
    {
      page <- read_html(recipe_url)


      image_element <- page %>%
        html_element(".primary-image__image")


      if (!is.na(image_element)) {
        image_url <- image_element %>%
          html_attr("src")
        return(image_url)
      } else {
        og_image_element <- page %>%
          html_element("meta[property='og:image']")
        if (!is.na(og_image_element)) {
          og_image_url <- og_image_element %>%
            html_attr("content")
          return(og_image_url)
        } else {
          cat(" -> Image not found for URL:", recipe_url, "\n")
          return(NA_character_)
        }
      }
    },
    error = function(e) {
      cat(" -> Error processing URL:", recipe_url, "\n   Error:", e$message, "\n")
      return(NA_character_)
    }
  )
}


cuisines_subset <- cuisines %>% head(20)
image_urls <- map_chr(cuisines_subset$url, get_image_url)


cuisines_subset <- cuisines_subset %>%
  mutate(url_image = image_urls)


print(head(cuisines_subset[, c("name", "url", "url_image")]))


full_image_urls <- map_chr(cuisines$url, get_image_url)
cuisines_with_images <- cuisines %>% mutate(url_image = full_image_urls)
write.csv(cuisines_with_images, "cuisines_with_images.csv")
