install.packages("rvest")
install.packages("dplyr")
install.packages("stringr")


library(rvest)
library(dplyr)
library(stringr)

# =========================
# FUNCTION: GET FULL ARTICLE CONTENT
# =========================
get_article_content <- function(article_url) {
  page <- tryCatch(read_html(article_url), error = function(e) return(NA))
  if (is.na(page)) return(NA)
  
  content <- page %>%
    html_elements(".pb-20.clearfix p") %>%
    html_text2() %>%
    str_squish() %>%
    paste(collapse = " ")
  
  if (is.na(content) || nchar(content) == 0) return(NA)
  return(content)
}

# =========================
# FUNCTION: SCRAPE PAGE
# =========================
scrape_page <- function(page_num, section = "bangladesh") {
  
  url <- if (section == "sports") {
    paste0("https://www.thedailystar.net/sports?page=", page_num)
  } else if (section == "business") {
    paste0("https://www.thedailystar.net/business?page=", page_num)
  } else {
    paste0("https://www.thedailystar.net/news/", section, "?page=", page_num)
  }
  
  webpage <- read_html(url)
  
  headlines <- webpage %>%
    html_elements("h3 a") %>%
    html_text2() %>%
    str_squish()
  
  links <- webpage %>%
    html_elements("h3 a") %>%
    html_attr("href") %>%
    paste0("https://www.thedailystar.net", .)
  
  summaries <- webpage %>%
    html_elements("p") %>%
    html_text2() %>%
    str_squish()
  
  n <- min(length(headlines), length(summaries), length(links))
  
  contents <- vector("character", n)
  
  for (i in 1:n) {
    cat("Scraping article", i, "of", n,
        "| Page:", page_num,
        "| Section:", section, "\n")
    contents[i] <- get_article_content(links[i])
  }
  
  data.frame(
    Headline = headlines[1:n],
    Summary  = summaries[1:n],
    Link     = links[1:n],
    Section  = section,
    Content  = contents,
    stringsAsFactors = FALSE
  )
}

page_limits <- list(
  bangladesh = 10,
  world      = 5,
  sports     = 3,
  business   = 2
)

all_news <- data.frame()

for (sec in names(page_limits)) {
  for (i in 1:page_limits[[sec]]) {
    cat("Scraping", sec, "page", i, "\n")
    page_data <- scrape_page(i, section = sec)
    all_news <- bind_rows(all_news, page_data)
  }
}

# REMOVE DUPLICATES
all_news <- distinct(all_news)

save_path <- "C:/Users/Hp/OneDrive - American International University-Bangladesh/Documents/DataScience project/bangladesh_world_news3.csv"

write.csv(
  all_news,
  file = save_path,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# =========================
table(all_news$Section)
