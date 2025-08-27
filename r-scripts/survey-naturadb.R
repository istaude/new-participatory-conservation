library(readr)
library(tidyverse)
library(ggrepel)
library(scales)
library(patchwork)
library(tidygeocoder) 
library(sf)
library(giscoR)  
library(ggnewscale)
library(showtext)
font_add_google(name = "Roboto Condensed", family = "RobotoCondensed")
showtext_auto()


# reusable theme
title_theme <- theme(
  plot.title.position = "plot",                    # align to plot region
  plot.caption.position = "plot",
  plot.title = element_text(
    family = "RobotoCondensed", face = "bold",
    hjust = 0, margin = margin(b = 6), size = 12
  ),
  plot.subtitle = element_text(
    family = "RobotoCondensed",
    hjust = 0, vjust=-0.1, margin = margin(b = 10), size = 10
  ),
  plot.margin = margin(10, 12, 10, 12)            # SAME margins both plots
)

# load data
dat <- read_csv("data/survey-naturadb.csv")

# question 1
# pick column
q_col <- dat %>%
  select(matches("Hast du dich bisher schon an Maßnahmen zum Schutz von Wildpflanzen in der Natur beteiligt\\?")) %>%
  names()
stopifnot(length(q_col) == 1)

# change to english, and calculate percentages
plot_df <- dat %>%
  transmute(response_de = .data[[q_col]]) %>%
  mutate(
    response_en = recode(
      response_de,
      "Ja, regelmäßig"        = "Yes, regularly",
      "Ja, gelegentlich"      = "Yes, occasionally",
      "Nein, bisher noch nicht" = "No, not yet",
      .default = NA_character_
    ),
    response_en = factor(
      response_en,
      levels = c("Yes, regularly", "Yes, occasionally", "No, not yet")
    )
  ) %>%
  filter(!is.na(response_en)) %>%
  count(response_en, name = "n") %>%
  mutate(
    pct = 100 * n / sum(n),
    label = paste0(round(pct, 1), "%")
  )

cols <- c("Yes, regularly"   = "#67a61f",
           "Yes, occasionally" = "#e6ab01",
           "No, not yet"       = "#e72a8a")   # pick any 3rd you like


# plot
ggplot(plot_df, aes(x = 1, y = pct, fill = response_en)) +
  geom_col(width = 1, color = "white", linewidth = 1) +
  coord_polar(theta = "y") +
  geom_text(aes(x = 1.12, label = label),
            position = position_stack(vjust = 0.5),
            size = 3.2, family = "RobotoCondensed") +
  scale_fill_manual(values = cols, name = NULL) +
  labs(
    title = "Have you taken part so far?",
    subtitle = paste0("N = ", comma(sum(plot_df$n)), " responses"),
    x = NULL, y = NULL
  ) +
  theme_void(base_size = 12, base_family = "RobotoCondensed") +
  title_theme -> fig2a



# question 2
# pick column
q_col <- dat %>%
  select(matches("Angenommen, es gäbe in deiner Region gut organisierte und betreute Mitmach-Möglichkeiten.*wie wahrscheinlich wäre es dann, dass du in den nächsten 12 Monaten mitmachst\\?")) %>%
  names()

stopifnot(length(q_col) == 1)

# coerce to ordered 1..5 (handles numeric or character) ---
likert <- dat %>%
  transmute(ans = .data[[q_col]]) %>%
  mutate(ans = as.character(ans)) %>%                 # ensure character
  mutate(ans = recode(ans,
                      "1" = "1", "2" = "2", "3" = "3", "4" = "4", "5" = "5",
                      .default = NA_character_)) %>%  # drop anything unexpected
  filter(!is.na(ans)) %>%
  mutate(ans = factor(ans, levels = c("1","2","3","4","5"), ordered = TRUE))

N_tot <- nrow(likert)

# counts with a numeric score for fill
df_counts <- likert %>%
  count(ans, name = "n") %>%
  mutate(
    ans_num = as.numeric(as.character(ans)),      # <- numeric 1..5
    pct = n / sum(n),
    lab = paste0(n, " (", scales::percent(pct, accuracy = 0.1), ")")
  )

grad_cols <- c("#e72a8a", "#e6ab01", "#67a61f")    # magenta → amber → green

ggplot(df_counts, aes(x = factor(ans_num), y = n, fill = ans_num)) +
  geom_col(alpha = 0.9, width = 0.8, color = NA) +
  geom_text(aes(label = lab), vjust = -0.4, size = 3.2, family = "RobotoCondensed") +
  scale_fill_gradientn(colours = grad_cols, limits = c(1, 5), guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  scale_x_discrete(
    labels = c(
      "1" = "1\n(not at all likely)",
      "2" = "2",
      "3" = "3",
      "4" = "4",
      "5" = "5\n(very likely)"
    )
  ) +
  labs(
    title    = "Would you join if good local options were available?",
    subtitle = paste0("N = ", comma(N_tot), " responses"),
    x = NULL, y = NULL
  ) +
  theme_minimal(base_size = 12, base_family = "RobotoCondensed") +
  title_theme -> fig2b





# question 3
# select col
q_col <- dat %>%
  select(matches("Welche Gründe halten dich aktuell davon ab, dich \\(stärker\\) direkt in der Natur für Wildpflanzen zu engagieren\\?")) %>%
  names()
stopifnot(length(q_col) == 1)

# german options
opts_de <- c(
  "❌ Ich kenne keine oder nur sehr wenige Mitmach-Angebote in meiner Region",
  "⏰ Zeitmangel oder andere Verpflichtungen",
  "🤝 Mir fehlt ein soziales Umfeld, das mitmachen würde",
  "🧍 Gesundheitliche oder körperliche Einschränkungen",
  "🚗 Zu weit entfernt / schwer erreichbar von meinem Wohnort",
  "🌀 Zu komplizierte Abläufe oder unübersichtliche Organisation",
  "🌱 Momentan kein persönliches Interesse / andere Prioritäten",
  "Anderes Hindernis"
)

# english
opts_en <- c(
  "No/few opportunities in my region",
  "Lack of time / other commitments",
  "Lack of social circle to join",
  "Health or physical limitations",
  "Too far / hard to reach",
  "Procedures too complicated / unclear",
  "No personal interest / other priorities",
  "Other obstacle"
)

# count selections by detecting each option string
x <- dat[[q_col]] %>% as.character()
N_tot <- sum(!is.na(x))

counts <- purrr::map_int(
  opts_de,
  ~ sum(stringr::str_detect(x, stringr::fixed(.x, ignore_case = FALSE)), na.rm = TRUE)
)

df_bar <- tibble(option_de = opts_de, option_en = opts_en, n = counts) %>%
  mutate(pct = n / sum(n),
         lab = paste0(n, " (", percent(pct, accuracy = 0.1), ")")) %>%
  arrange(n) %>%                                    # smallest at top for coord_flip()
  mutate(option_en = factor(option_en, levels = option_en))

# plot
fill_col <- "#7570b3"


ggplot(df_bar, aes(option_en, n)) +
  geom_col(fill = "#8e79c6", width = 0.75, alpha = 0.9) +
  geom_text(aes(label = lab), hjust = -0.1, size = 3.2, family = "RobotoCondensed") +
  coord_flip(clip = "off") +
  scale_x_discrete(position = "top") +   # <-- puts category labels on the right
  scale_y_continuous(expand = expansion(mult = c(0, 0.08)), limits = c(0,1450)) +
  labs( title = "What is holding you back?",
        subtitle = paste0("N = ", comma(N_tot), " responses"),
        x = NULL, y = NULL) +
  theme_minimal(base_size = 12, base_family = "RobotoCondensed") +
  title_theme -> fig2c


# mulitplot
(fig2a | fig2b) / fig2c +
  plot_layout(widths = c(.6, 1)) +
  plot_annotation(
    tag_levels = "a",
    theme = theme(
      plot.tag.position = c(0.01, 0.99),
      plot.tag = element_text(family = "RobotoCondensed", size = 12, face = "bold",
                              margin = margin(b = 6)),
      plot.margin = margin(8, 12, 8, 12)
    )
  ) &
  theme(plot.title = element_text(margin = margin(t = 8)),
        plot.margin = margin(8, 12, 8, 12))

showtext_opts(dpi=600)
ggsave(
  filename = "figures/q1to3.svg",
  width = 11,                  
  height = 8,
  dpi = 600,                 
  units = "in",
  bg = "white"
)
showtext_opts(dpi=96)




# mapping interest across Germany
# load survey
likert_col <- dat %>%
  select(matches("Angenommen, es gäbe in deiner Region gut.*12 Monaten mitmachst\\?")) %>%
  names()
plz_col <- "Postleitzahl"
stopifnot(length(likert_col) == 1, plz_col %in% names(dat))

survey <- dat %>%
  transmute(
    plz5  = str_pad(str_extract(.data[[plz_col]], "\\d{4,5}"), 5, pad = "0"),
    score = suppressWarnings(as.integer(as.character(.data[[likert_col]])))
  ) %>%
  filter(!is.na(plz5), str_detect(plz5, "^\\d{5}$"), !is.na(score))

# load PLZ
# pls note this file is not uploaded on github given its large size
# the file can be downloaded directly from e.g., https://www.suche-postleitzahl.org/downloads
zipcodes <- st_read("data/georef-germany-postleitzahl.geojson", quiet = TRUE) %>%
  st_transform(4326) %>%
  mutate(
    plz_code = str_pad(as.character(plz_code), 5, pad = "0"),
    krs_code = as.character(krs_code)
  )

# most common krs_code per PLZ (in case PLZ spans multiple districts)
plz2krs <- zipcodes %>%
  st_drop_geometry() %>%
  count(plz_code, krs_code, name = "n") %>%
  group_by(plz_code) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(plz_code, krs_code)

# attach krs_code to each respondent and aggregate by krs_code
survey_krs <- survey %>%
  left_join(plz2krs, by = c("plz5" = "plz_code")) %>%
  filter(!is.na(krs_code))

agg_krs <- survey_krs %>%
  group_by(krs_code) %>%
  summarise(
    n_total       = n(),
    n_willing     = sum(score %in% c(4, 5)),
    share_willing = n_willing / n_total,
    .groups = "drop"
  )

# dissolve polygons to krs_code and join data
krs_polys <- rmapshaper::ms_dissolve(zipcodes, field = "krs_code") %>%
  rmapshaper::ms_simplify(keep = 0.2, keep_shapes = TRUE)

map_sf <- krs_polys %>%
  left_join(agg_krs, by = "krs_code") %>%
  mutate(
    n_total       = replace_na(n_total, 0L),
    n_willing     = replace_na(n_willing, 0L),
    share_willing = if_else(n_total > 0, share_willing, NA_real_)
  )


# now map
map_zero <- dplyr::filter(map_sf, n_willing == 0)
map_pos  <- dplyr::filter(map_sf, n_willing > 0)

ggplot() +

  geom_sf(data = map_pos, aes(fill = n_willing), color = NA) +
  scale_fill_viridis_c(
    name   = "Community stewards\nper district",
    option = "H",
    trans  = "sqrt",
    breaks = scales::pretty_breaks(5),
    guide  = guide_colorbar(order = 1)
  ) +
  ggnewscale::new_scale_fill() +

  geom_sf(data = map_zero, aes(fill = "Zero"), color = NA) +
  scale_fill_manual(
    name   = NULL,
    values = c("Zero" = "grey92"),
    breaks = "Zero",
    labels = "0 respondents",
    guide  = guide_legend(order = 2)
  ) +
  coord_sf(expand = FALSE) +
  theme_void(base_family = "RobotoCondensed") +
  theme(panel.grid = element_blank(),
        plot.caption = element_text(size = 10, hjust = 0, 
                                    face = "italic",
                                    color = "grey40",
                                    family = "RobotoCondensed")) +
  labs(caption = "Based on survey data from ~1,948 respondents.")


showtext_opts(dpi=600)
ggsave(
  filename = "figures/map.svg",
  width = 6,                  
  height = 6,
  dpi = 600,                 
  units = "in",
  bg = "white"
)
showtext_opts(dpi=96)


# training, time commit, and age

# helper to make a pie chart
make_pie <- function(data, col, title, palette, order_levels = NULL) {
  df <- data %>%
    transmute(resp = .data[[col]]) %>%
    filter(!is.na(resp), resp != "") %>%
    count(resp, name = "n") %>%
    mutate(pct = n / sum(n),
           lab = paste0(round(100*pct, 1), "%"))
  if (!is.null(order_levels)) {
    df <- df %>%
      mutate(resp = factor(resp, levels = order_levels)) %>%
      arrange(resp)
  }
  ggplot(df, aes(x = 1, y = pct, fill = resp)) +
    geom_col(color = "white", width = 1) +
    coord_polar(theta = "y") +
    scale_fill_manual(values = palette) +
    geom_text(aes(x = 1.28, label = lab),
              position = position_stack(vjust = 0.5),
              family = "RobotoCondensed", color = "white", size = 4.5) +
    theme_void(base_family = "RobotoCondensed") +
    labs(title = title, subtitle = paste0("N = ", sum(df$n), " responses")) +
    theme(plot.title = element_text(face = "bold"),
          legend.title = element_blank())
}

 
# a) Training willingness
q_training <- dat %>% 
  select(matches("Wärst du grundsätzlich interessiert.*Training")) %>% 
  names()
stopifnot(length(q_training) == 1)

df_training <- dat %>%
  transmute(resp_de = .data[[q_training]]) %>%
  mutate(resp_en = recode(resp_de,
                          "Ja, auf jeden Fall"                         = "Yes, definitely",
                          "Ja, vielleicht, je nach Thema / Aufwand"   = "Depends on topic/effort",
                          "Nein, eher nicht"                          = "No, probably not",
                          .default = NA_character_
  )) %>%
  filter(!is.na(resp_en))

cols_training <- c(
  "Yes, definitely"                  = "#67a61f",
  "Depends on topic/effort"  = "#e6ab01",
  "No, probably not"                 = "#e72a8a"
)

pie_training <- df_training %>%
  rename(resp = resp_en) %>%
  make_pie(col = "resp",
           title = "Would you participate in training?",
           palette = cols_training,
           order_levels = c("Yes, definitely",
                            "Depends on topic/effort",
                            "No, probably not"))

# b) Time commitment per month
q_time <- dat %>%
  select(matches("Wie viel Zeit könntest du dir im Durchschnitt pro Monat")) %>%
  names()
stopifnot(length(q_time) == 1)

df_time <- dat %>%
  transmute(resp_de = .data[[q_time]]) %>%
  mutate(resp_en = recode(resp_de,
                          "0–2 Std."         = "0–2 h",
                          "3–5 Std."         = "3–5 h",
                          "6–10 Std."        = "6–10 h",
                          "Mehr als 10 Std." = ">10 h",
                          .default = NA_character_
  )) %>%
  filter(!is.na(resp_en))


cols_time <- c("0–2 h"  = "#e72a8a",
               "3–5 h"  = "#e6ab01",
               "6–10 h" = "#7570b3",
               ">10 h"  = "#67a61f")


pie_time <- df_time %>%
  rename(resp = resp_en) %>%
  make_pie(col = "resp",
           title = "How much time could you commit monthly?",
           palette = cols_time,
           order_levels = c("0–2 h","3–5 h","6–10 h",">10 h"))


# c) Age
q_age <- dat %>%
  select(matches("\\bAlter\\b")) %>%
  names()
stopifnot(length(q_age) == 1)

df_age <- dat %>%
  transmute(resp_de = str_squish(as.character(.data[[q_age]]))) %>%
  mutate(resp_en = recode(resp_de,
                          "Unter 30" = "Under 30",
                          "30–44"    = "30–44",
                          "45–59"    = "45–59",
                          "60+"      = "60+",
                          .default = NA_character_
  )) %>%
  filter(!is.na(resp_en))

cols_age <- c("Under 30" = "#e72a8a",
              "30–44"    = "#e6ab01",
              "45–59"    = "#7570b3",
              "60+"      = "#67a61f")

pie_age <- df_age %>%
  rename(resp = resp_en) %>%
  make_pie(col = "resp",
           title = "Age of respondents",
           palette = cols_age,
           order_levels = c("Under 30","30–44","45–59","60+"))

# Combine into panel (patchwork)
(pie_training | pie_time | pie_age) +
  plot_annotation(tag_levels = "a")


showtext_opts(dpi=600)
ggsave(
  filename = "figures/training-time-age.svg",
  width = 12,                  
  height = 4,
  dpi = 600,                 
  units = "in",
  bg = "white"
)
showtext_opts(dpi=96)


# last figure for native plant gardening and importance of conservation
col_self <- dat %>%
  select(matches("^Wie stark siehst du dich selbst als Naturgärtner:in")) %>%
  names()

col_import <- dat %>%
  select(matches("^Wie wichtig ist dir die Erhaltung heimischer Pflanzenarten persönlich\\?")) %>%
  names()

stopifnot(length(col_self) == 1, length(col_import) == 1)


# prepare counts
df_xy <- dat %>%
  transmute(
    self  = as.integer(as.character(.data[[col_self]])),    
    imprt = as.integer(as.character(.data[[col_import]]))
  ) %>%
  filter(between(self, 1, 5), between(imprt, 1, 5))

N_tot <- nrow(df_xy)

ct <- df_xy %>%
  count(self, imprt, name = "n") %>%
  complete(self = 1:5, imprt = 1:5, fill = list(n = 0))

ggplot(ct, aes(x = imprt, y = self)) +
  geom_point(aes(size = n), shape = 21, fill = "#1c9e77", color = "white", stroke = 0.3) +
  scale_size_area(name = "Respondents", max_size = 18, breaks = pretty_breaks(4)) +
  scale_x_continuous(
    breaks = 1:5,
    labels = c("1\n(not at all important)", "2", "3", "4", "5\n(very important)")
  ) +
  scale_y_continuous(
    breaks = 1:5,
    labels = c("1\n(not at all)", "2", "3", "4", "5\n(very strongly)")
  ) +
  labs(
    x = "Importance of conserving native plant species",
    y = "Self-identification as a native-plant gardener",
    title = "How native-plant gardener identity relates to perceived importance of plant conservation",
    subtitle = paste0("Point size = number of respondents (N = ", comma(N_tot), ")")
  ) +
  theme_minimal(base_size = 12, base_family = "RobotoCondensed") +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.2, color = "grey85"),
    plot.title = element_text(face = "bold")
  )

showtext_opts(dpi=600)
ggsave(
  filename = "figures/joint-distribution.svg",
  width = 10,                  
  height = 8,
  dpi = 600,                 
  units = "in",
  bg = "white"
)
showtext_opts(dpi=96)
