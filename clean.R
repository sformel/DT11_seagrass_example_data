library(tidyverse)

#data downloaded 2026-05-06
# from https://www.godac.jamstec.go.jp/ipt/resource?r=bdcj_mot-sb
# occurrence table was manually zipped to play nice with GitHub

df <- read_tsv(file = "data/dwca-bdcj_mot-sb-v1.85/occurrence.txt.zip") |>
  janitor::remove_empty("cols") |>
  filter(str_detect(scientificName, "Zostera")) |>
  filter(locality %in% c("Futtsu", "Kirikiri, Otsuchi", "Akinada-Ikunoshima")) |>
  mutate(
    event_start = parse_date_time(
      str_extract(eventDate, "^[^/]+"),
      orders = "YmdHMz"
    ),
    year = year(event_start)
  )

# Identify quadrat-events with any "Present but unmeasured" species
bad_events <- df |>
  filter(occurrenceStatus == "Present" & is.na(organismQuantity)) |>
  distinct(fieldNumber, locality, eventDate)

df_clean <- df |>
  filter(scientificName != "Zostera caespitosa") |>
  anti_join(bad_events, by = c("fieldNumber", "locality", "eventDate"))

# Verify
df_clean |> count(fieldNumber, locality, eventDate) |> count(n)
df_clean |> count(scientificName)


# build quadrat table
quadrats <- df_clean |>
  group_by(fieldNumber, locality, eventDate, event_start, year,
           decimalLatitude, decimalLongitude) |>
  summarise(
    n_species_present = sum(occurrenceStatus == "Present"),
    species_present = paste(sort(scientificName[occurrenceStatus == "Present"]),
                            collapse = "; "),
    total_cover = sum(organismQuantity, na.rm = TRUE),
    has_seagrass = n_species_present > 0,
    .groups = "drop"
  )


# plots ------

# Plot 1: Frequency of occurrence (extent proxy)
quadrats |>
  group_by(locality, year) |>
  summarise(
    n_quadrats = n(),
    n_with_seagrass = sum(has_seagrass),
    frequency = n_with_seagrass / n_quadrats,
    .groups = "drop"
  ) |>
  ggplot(aes(year, frequency, color = locality)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  labs(y = "Quadrats with Zostera (%)", x = "Year", color = "Locality",
       title = "Frequency of Zostera occurrence",
       subtitle = "Proxy for areal extent — see workshop discussion") +
  theme_minimal()

# Plot 2: Total cover per occupied quadrat
quadrats |>
  filter(has_seagrass) |>
  ggplot(aes(factor(year), total_cover, fill = locality)) +
  geom_boxplot() +
  facet_wrap(~ locality, ncol = 1) +
  labs(x = "Year", y = "Total Zostera cover per quadrat (%)",
       title = "Percent cover distributions over time") +
  theme_minimal() +
  theme(legend.position = "none")

# Plot 3: Species composition over time
df_clean |>
  filter(occurrenceStatus == "Present") |>
  count(locality, year, scientificName) |>
  group_by(locality, year) |>
  mutate(prop = n / sum(n)) |>
  ggplot(aes(year, prop, fill = scientificName)) +
  geom_area(alpha = 0.85) +
  facet_wrap(~ locality, ncol = 1) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Year", y = "Proportion of presence records",
       fill = "Species", title = "Zostera species composition over time") +
  scale_fill_brewer(palette = "Set2") +
  theme_minimal()

# Plot 4: Map of localities
quadrats |>
  distinct(locality, decimalLatitude, decimalLongitude) |>
  ggplot(aes(decimalLongitude, decimalLatitude)) +
  borders("world", regions = "Japan", fill = "grey90", colour = "grey70") +
  geom_point(aes(color = locality), size = 4) +
  geom_text(aes(label = locality), nudge_y = 0.5, size = 3) +
  coord_quickmap(xlim = c(128, 145), ylim = c(30, 46)) +
  labs(title = "Survey localities", x = NULL, y = NULL) +
  theme_minimal() +
  theme(legend.position = "none")


# make workshop materials ------

# ============================================================
# EXPORTS
# ============================================================

library(patchwork)

# --- 1. CSV: cleaned data with original DwC columns + year -----------------

df_export <- df_clean |>
  select(-event_start)

write_csv(df_export, "outputs/zostera_cleaned_3sites.csv")


# --- Build plot objects (so we can re-use them in PDFs) --------------------

p_map <- quadrats |>
  distinct(locality, decimalLatitude, decimalLongitude) |>
  ggplot(aes(decimalLongitude, decimalLatitude)) +
  borders("world", regions = "Japan", fill = "grey90", colour = "grey70") +
  geom_point(aes(color = locality), size = 4) +
  geom_text(aes(label = locality), nudge_y = 0.5, size = 3.5) +
  coord_quickmap(xlim = c(128, 145), ylim = c(30, 46)) +
  labs(title = "Survey localities",
       subtitle = "Monitoring Sites 1000 — Coastal Area Survey (Seagrass beds)",
       x = NULL, y = NULL) +
  theme_minimal() +
  theme(legend.position = "none")

# Earthquake epicenter (USGS): 2011 Tōhoku-Oki, Mw 9.1
epicenter <- tibble(
  label = "2011 Tōhoku-Oki epicenter\n(Mw 9.1, 11 March 2011)",
  lon = 142.373,
  lat = 38.297
)

p_map_with_epicenter <- quadrats |>
  distinct(locality, decimalLatitude, decimalLongitude) |>
  ggplot(aes(decimalLongitude, decimalLatitude)) +
  borders("world", regions = "Japan", fill = "grey90", colour = "grey70") +
  geom_point(aes(color = locality), size = 4) +
  geom_text(aes(label = locality), nudge_y = 0.5, size = 3.5) +
  geom_point(data = epicenter, aes(x = lon, y = lat),
             shape = 4, size = 5, stroke = 1.5, color = "red",
             inherit.aes = FALSE) +
  geom_text(data = epicenter, aes(x = lon, y = lat, label = label),
            nudge_y = -0.8, size = 3, color = "red", lineheight = 0.9,
            inherit.aes = FALSE) +
  coord_quickmap(xlim = c(128, 145), ylim = c(30, 46)) +
  labs(title = "Survey localities and 2011 Tōhoku-Oki earthquake epicenter",
       subtitle = "Monitoring Sites 1000 — Coastal Area Survey (Seagrass beds)",
       x = NULL, y = NULL) +
  theme_minimal() +
  theme(legend.position = "none")

p_frequency <- quadrats |>
  group_by(locality, year) |>
  summarise(
    n_quadrats = n(),
    n_with_seagrass = sum(has_seagrass),
    frequency = n_with_seagrass / n_quadrats,
    .groups = "drop"
  ) |>
  ggplot(aes(year, frequency, color = locality)) +
  geom_vline(xintercept = 2011, linetype = "dashed", color = "grey50") +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  labs(y = "Quadrats with Zostera (%)", x = "Year", color = "Locality",
       title = "Frequency of Zostera occurrence",
       subtitle = "Proxy for areal extent — dashed line marks 2011 Tōhoku event") +
  theme_minimal()

p_cover <- quadrats |>
  filter(has_seagrass) |>
  ggplot(aes(factor(year), total_cover, fill = locality)) +
  geom_boxplot() +
  facet_wrap(~ locality, ncol = 1) +
  labs(x = "Year", y = "Total Zostera cover per quadrat (%)",
       title = "Percent cover distributions over time",
       subtitle = "Quadrats with Zostera present only") +
  theme_minimal() +
  theme(legend.position = "none")

p_composition <- df_clean |>
  filter(occurrenceStatus == "Present") |>
  count(locality, year, scientificName) |>
  complete(scientificName, nesting(locality, year), fill = list(n = 0)) |>
  group_by(locality, year) |>
  mutate(prop = n / sum(n)) |>
  ggplot(aes(year, prop, fill = scientificName)) +
  geom_area(alpha = 0.85) +
  geom_vline(xintercept = 2011, linetype = "dashed", color = "grey30") +
  facet_wrap(~ locality, ncol = 1) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_brewer(palette = "Set2") +
  labs(x = "Year", y = "Proportion of presence records",
       fill = "Species",
       title = "Zostera species composition over time",
       subtitle = "Dashed line marks 2011 Tōhoku event") +
  theme_minimal()


# --- 2. Workshop PDF: map -> plots -> citations & summary ------------------
# ============================================================
# EXPORTS
# ============================================================

library(grid)
library(gridtext)

# Page setup
a4_width  <- 8.27
a4_height <- 11.69
margin_in <- 1
plot_margin_theme <- theme(plot.margin = margin(margin_in, margin_in,
                                                margin_in, margin_in, "in"))

dir.create("outputs", showWarnings = FALSE)

# --- 1. CSV ----------------------------------------------------------------
df_clean |>
  select(-event_start) |>
  write_csv("outputs/zostera_cleaned_3sites.csv")

# --- 2. Summary text page --------------------------------------------------
summary_html <- '
<span style="font-size:14pt;font-weight:bold">Why the 2011 drop at Kirikiri, Otsuchi?</span>

Kirikiri is on the Sanriku coast, which was severely impacted by the 11 March 2011 Tōhoku-Oki earthquake (Mw 9.1) and the subsequent tsunami. The drop in <i>Zostera</i> occurrence and cover from 2011 onward seems consistent with documented physical disturbance to coastal ecosystems in the region.<br>

<span style="font-size:14pt;font-weight:bold">Data source</span>

Biodiversity Center of Japan, Nature Conservation Bureau, Ministry of the Environment of Japan. <i>Monitoring Sites 1000 Project: Coastal Area Survey (Seagrass beds).</i> Dataset accessed via JAMSTEC GODAC IPT: https:&#47;&#47;www.godac.jamstec.go.jp&#47;ipt&#47;resource?r=bdcj_mot-sb<br>

<span style="font-size:14pt;font-weight:bold">2011 Tōhoku-Oki earthquake reference</span>

Peng, Z., Aiken, C., Kilb, D., Shelly, D. R., & Brodsky, E. E. (2012). Listening to the 2011 magnitude 9.0 Tohoku-Oki, Japan, earthquake. <i>Seismological Research Letters</i>, 83(2), 287-293. DOI: 10.1785&#47;gssrl.83.2.287<br>

<span style="font-size:14pt;font-weight:bold">Contact</span>

For questions about this example data, contact Steve Formel (steve [at] thedatapatch.com).
'

render_summary_page <- function() {
  grid.newpage()
  grid.draw(
    textbox_grob(
      summary_html,
      x = unit(margin_in, "in"),
      y = unit(a4_height - margin_in, "in"),
      width = unit(a4_width - 2 * margin_in, "in"),
      height = unit(a4_height - 2 * margin_in, "in"),
      hjust = 0, vjust = 1,
      halign = 0, valign = 1,
      gp = gpar(fontsize = 11, lineheight = 1.4),
      box_gp = gpar(col = NA),
      padding = unit(c(0, 0, 0, 0), "pt")
    )
  )
}

# --- 3. Workshop PDF (portrait) --------------------------------------------
cairo_pdf("outputs/zostera_workshop_plots.pdf",
          width = a4_width, height = a4_height,
          onefile = TRUE)   # important: keeps multiple pages in one file
print(p_map_with_epicenter + plot_margin_theme + 
        theme(panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)))
print(p_frequency + plot_margin_theme +
        theme(legend.position = "bottom",
              panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)))
print(p_cover + plot_margin_theme +
        theme(panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)))
print(p_composition + plot_margin_theme +
        theme(legend.position = "bottom",
              panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)))
render_summary_page()
dev.off()

# --- 4. Standalone map PDF (landscape) -------------------------------------
ggsave("outputs/zostera_map_localities.pdf",
       plot = p_map + plot_margin_theme +
         theme(panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)),
       width = 8.27, height = 11.69, units = "in",
       device = cairo_pdf)
