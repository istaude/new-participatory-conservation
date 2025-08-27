library(tidyverse)
library(forecast)
library(hrbrthemes)
library(extrafont)
library(showtext)
library(purrr)
library(patchwork)
font_add_google(name = "Roboto Condensed", family = "RobotoCondensed")
showtext_auto()

# download trend data from google trends
# when retrieved samples: March/April 2025
# time range: from Jan 1, 2008 to today's date
# time period: 12 m
# type: web search

# list of terms
terms <- c(
  "native plant garden",
  "garden for biodiversity",
  "garden for wildlife",
  "wildflower garden",
  "pollinator garden",
  
  "how to plant a native garden",
  "how to attract pollinators",
  "pollinator plants",
  "best plants for wildlife",
  "when to plant native seeds",
  
  "buy native plants",
  "native seed mix",
  "native plants for sale",
  "native plant sale near me",
  "native plants nursery near me"
)

# perhaps native seed mix, native wildflower seeds, wildflower meadow, wildflower seeds,
# wild flower mix seeds

# open all URLs to Google Trends (manual download step)
walk(terms, function(term) {
  url <- paste0("https://trends.google.com/trends/explore?date=2008-01-01%202025-01-01&q=", URLencode("naturgarten"))
  browseURL(url)
})

# process downloaded CSVs
# let's assume you saved them with term-based names, like:
# "pollinator garden-timeline.csv", "garden for biodiversity-timeline.csv", etc.

# define folder where you saved them
folder <- "data/GoogleTrends"

# build expected file names
files <- paste0(folder, "/", terms, "-timeline_Glimpse_Google-Trends.csv")

# read and combine all CSVs
trend_data <- map2_dfr(files, terms, function(file, term) {
  if (file.exists(file)) {
    read_csv(file, skip = 5) %>%
      mutate(term = term)
  } else {
    warning(paste("File not found:", file))
    NULL
  }
})



View(trend_data)
names(trend_data)

# add a category column
trend_data <- trend_data %>%
  mutate(
    category = case_when(
      term %in% c(
        "pollinator garden", "native plant garden", "garden for biodiversity",
        "garden for wildlife", "wildflower garden"
      ) ~ "Motivational",
      term %in% c(
        "how to plant a native garden", "how to attract pollinators", 
        "pollinator plants", "best plants for wildlife", 
        "when to plant native seeds"
      ) ~ "Practical guidance",
      term %in% c(
        "buy native plants", "native seed mix", "native plants for sale", 
        "native plant sale near me", "native plants nursery near me"
      ) ~ "Action-oriented"
    ),
    category = factor(category, levels = c("Motivational", "Practical guidance", "Action-oriented")),
    
    # order for column-wise fill: each column is one category, 5 rows per column
    term = factor(term, levels = c(
      "native plant garden", "how to plant a native garden", "buy native plants",
      "pollinator garden", "how to attract pollinators", "native seed mix",
      "garden for biodiversity", "pollinator plants", "native plants for sale",
      "garden for wildlife", "best plants for wildlife", "native plant sale near me",
      "wildflower garden", "when to plant native seeds", "native plants nursery near me"
    ))
  )


# use a custom palette by category
category_palette <- c(
  "Motivational" = "#1b9e77",        # green
  "Practical guidance" = "#7570b3", # purple
  "Action-oriented" = "#d95f02"     # orange
)


fig1b <- ggplot(trend_data, aes(x = Time, y = `Normalized Value (0-100)`)) +
  geom_line(color = "grey70") +
  geom_smooth(aes(color = category), se = FALSE, size = .7) +
  facet_wrap(~ term, ncol = 3) +
  scale_color_manual(values = category_palette) +
  labs(
    x = "Date",
    y = "Search interest",
    color = "Engagement level"
  ) +
  theme_minimal(base_size = 12, base_family = "RobotoCondensed") +
  theme(
    strip.text = element_text(hjust = 0, face = "plain", size = 11),
    legend.position = "none",
    legend.title = element_text(hjust = 0, face = "plain", size = 11),
    panel.grid.minor = element_blank()
  )

showtext_opts(dpi=600)
ggsave(
  filename = "figures/individual_trend_plot.png",
  width = 7,                   # in inches
  height = 10,
  dpi = 600,                    # high-resolution
  units = "in",
  bg = "white"
)
showtext_opts(dpi=96)





# combine terms per category by means of a pca
# reshape to wide format for pca
wide_trends <- trend_data %>%
  select(Time, term, value = `Normalized Value (0-100)`) %>%
  pivot_wider(names_from = term, values_from = value)

# add category metadata
term_categories <- data.frame(
  term = c(
    # Motivational
    "pollinator garden", "native plant garden", "garden for biodiversity",
    "garden for wildlife", "wildflower garden",
    # Practical
    "how to plant a native garden", "how to attract pollinators", "pollinator plants",
    "best plants for wildlife", "when to plant native seeds",
    # Action
    "buy native plants", "native seed mix", "native plants for sale", 
    "native plant sale near me", "native plants nursery near me"
  ),
  category = rep(c("Motivational", 
                   "Practical guidance", 
                   "Action-oriented"), 
                 each = 5)
)

# compute pca per category
trend_index <- term_categories %>%
  split(.$category) %>%
  map_df(function(df_cat) {
    # subset only those columns
    cat_terms <- df_cat$term
    df_sub <- wide_trends %>%
      select(Time, all_of(cat_terms)) %>%
      drop_na()
    
    # perform pca (centered & scaled)
    pca_res <- prcomp(df_sub %>% select(-Time), center = TRUE, scale. = TRUE)
    
    # extract first pc
    tibble(
      Time = df_sub$Time,
      index = pca_res$x[, 1],  # first principal component
      category = unique(df_cat$category)
    )
  })

# rescale pca 1 axis
rescale_01 <- function(x) {
  (x - min(x)) / (max(x) - min(x)) * 100
}

trend_index <- trend_index %>%
  group_by(category) %>%
  mutate(index_scaled = rescale_01(index),
         category = factor(category, levels = c("Motivational", 
                                                "Practical guidance", 
                                                "Action-oriented")),
  )


category_palette <- c(
  "Motivational" = "#1b9e77",        # green
  "Practical guidance" = "#7570b3", # purple
  "Action-oriented" = "#d95f02"     # orange
)

fig1a <- ggplot(trend_index, aes(x = Time, y = index_scaled)) +
  geom_line(colour = "grey70") +
  facet_wrap(~ category, ncol = 3) +
  scale_color_manual(values = category_palette) +
  geom_smooth(aes(color = category), se = FALSE, size = .7) +
  labs(
    x = "Date",
    y = "Aggregate search interest (PC1, rescaled 0–100)",
    color = "Engagement level"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text = element_text(face = "plain", size = 11),
    text = element_text(family = "RobotoCondensed"),
    legend.position = "none"
  )


showtext_opts(dpi=600)
ggsave(
       filename = "figures/pca_trend_index_plot.png",
       width = 8,                   # in inches
       height = 5,
       dpi = 600,                    # high-resolution
       units = "in",
       bg = "white"
)
showtext_opts(dpi=96)


# composite figure
fig1a / fig1b  +
  plot_annotation(
    tag_levels = 'a',   # gives (a), (b),
    theme = theme(
      plot.tag = element_text(family = "RobotoCondensed", size = 12)
    )
  )

showtext_opts(dpi=600)
ggsave(
  filename = "figures/composite-figure.svg",
  width = 9,                   # in inches
  height = 10.5,
  dpi = 600,                    # high-resolution
  units = "in",
  bg = "white"
)
showtext_opts(dpi=96)
