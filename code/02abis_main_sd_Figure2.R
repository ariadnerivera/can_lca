# -------------------------------------
# Script: 02abis_main_sd_Figure2.R
# Purpose:
#   Creates Figure 2 radar plots showing the item endorsement probabilities

# Output:
#   results/figures/Figure2_ItemEndorsementProbs.pdf
# -------------------------------------


library(tidyverse)
library(patchwork)
library(ggtext)


dir_mplus   <- here("results", "lca", "main", "sd")
dir_figures <- here("results", "figures" )


# Read LCA results
main_c4 <- readModels(file.path(dir_mplus, "c4_lca_main_sd.out"), quiet = TRUE)

# Read labels table
labels_df <- read.csv(here("data", "3_analytic", "lca_provisions_category_labels.csv"))


probabilities <- main_c4$parameters$probability.scale


probabilities2 <- probabilities %>%
  mutate(
    var   = tolower(param),
    level = as.integer(category) - 1L
    # If the Mplus variable is named TAX2 but coded with the collapsed
    # 4-category scheme (as in Table S4), uncomment the next line:
    # , var = if_else(var == "tax2", "tax3", var)
  ) %>%
  left_join(
    labels_df %>% select(domain, provision, var, level, short_label, full_label),
    by = c("var", "level")
  )

# Stop if any item category didn't find a label
unmatched <- probabilities2 %>%
  filter(is.na(short_label)) %>%
  distinct(param, category)
if (nrow(unmatched) > 0) {
  print(unmatched)
  stop("Some item categories did not match the label table.")
}


# 2. Recode Mplus class numbers to manuscript class numbers/labels
# `No RCL` = Class4,
# `Pre-commercial` = Class3,
# `Full Access` = Class2,
# `Dispensary Access` = Class1

class_key <- tibble(
  LatentClass = c(4, 3, 2, 1),   # Mplus class number
  class_num   = 1:4,             # Manuscript class number
  class_label = c("No RCL", "Pre-commercial", "Full Access", "Dispensary Access")
)

# ---------------------------------------------------------------
# 3. Drop reference categories (same exclusions as before)
#    - level 0: "None" / "N/A" for every item
#    - Driving – General and Open container – No law
# ---------------------------------------------------------------
wrap_width <- 12

plot_data <- probabilities2 %>%
  mutate(
    LatentClass = readr::parse_number(as.character(LatentClass)),
    est         = as.numeric(est)
  ) %>%
  filter(
    level != 0,
    !(var %in% c("drvpr2", "opncn") & level == 1)
  ) %>%
  left_join(class_key, by = "LatentClass")


# Axis order follows the label table (domain -> provision -> level).
# The order is the same for every class, so the panels can be compared.
item_order <- labels_df %>%
  semi_join(plot_data, by = c("var", "level")) %>%
  pull(short_label) %>%
  unique()

plot_data <- plot_data %>%
  mutate(
    short_label = factor(short_label, levels = item_order),
    provision   = factor(provision, levels = unique(labels_df$provision)),
    x_lab = factor(
      str_wrap(as.character(short_label), wrap_width),
      levels = str_wrap(item_order, wrap_width)
    )
  )

n_items <- length(item_order)

label_df <- tibble(
  x_lab = factor(str_wrap(item_order, wrap_width), levels = levels(plot_data$x_lab)),
  idx   = seq_len(n_items)
) %>%
  mutate(
    # coord_polar starts at 12 o'clock and runs clockwise;
    # discrete item i is centered at (i - 0.5) / n of the circle
    theta = 2 * pi * (idx - 0.5) / n_items,
    # Push each label away from the center:
    # right side starts at the edge (hjust 0), left side ends at it (hjust 1)
    hjust = 0.5 - 0.5 * sin(theta),
    vjust = 0.5 - 0.5 * cos(theta)
  )



# ---------------------------------------------------------------
# 4. Plot function (one definition used for every class)
# ---------------------------------------------------------------
label_r <- 1.08   # radius where the labels are anchored (just outside the 1.0 gridline)

plot_class_radar <- function(data, class_id) {
  d <- data %>% filter(class_num == class_id)
  
  ggplot(d, aes(x = x_lab, y = est)) +
    geom_hline(
      yintercept = c(0.25, 0.5, 0.75, 1),
      color = "lightgrey", linewidth = 0.3
    ) +
    geom_col(aes(fill = provision), alpha = 0.9, width = 0.85) +
    annotate(
      "text", x = 0.5, y = c(0.5, 1), label = c("0.5", "1"),
      size = 2.5, color = "gray30"
    ) +
    # Labels drawn outside the circle
    geom_text(
      data = label_df,
      aes(x = x_lab, y = label_r, label = x_lab, hjust = hjust, vjust = vjust),
      inherit.aes = FALSE,
      size = 2.3, lineheight = 0.85, color = "gray15"
    ) +
    scale_y_continuous(limits = c(0, label_r), expand = c(0, 0), oob = scales::squish) +
    scale_x_discrete(drop = FALSE) +
    coord_polar(clip = "off") +          # lets labels extend beyond the panel
    labs(
      title = paste0("Class ", class_id, ": ", unique(d$class_label)),
      x = NULL, y = NULL
    ) +
    theme_minimal(base_size = 10) +
    theme(
      panel.grid      = element_blank(),
      axis.text       = element_blank(), # labels now come from geom_text
      legend.position = "none",
      plot.title      = element_text(hjust = 0.5, face = "bold", margin = margin(b = 25)),
      plot.margin     = margin(t = 10, r = 45, b = 25, l = 45)  # room for the outer labels
    )
}

lt2 <- plot_class_radar(plot_data, 2)
lt3 <- plot_class_radar(plot_data, 3)
lt4 <- plot_class_radar(plot_data, 4)



lt2
lt3
lt4

# Combine graphs in a panel 
key_df <- labels_df %>%
  semi_join(plot_data %>% distinct(var, level), by = c("var", "level")) %>%
  distinct(short_label, full_label) %>%
  mutate(short_label = factor(short_label, levels = item_order)) %>%
  arrange(short_label)

key_text <- paste0(key_df$short_label, ": ", key_df$full_label, collapse = "; ")

note_text <- paste0(
  "Note: Each bar's length represents the model-estimated item-response probability ",
  "of a policy provision category, conditional on class membership (range 0-1). ",
  "Reference categories (no provision or does not apply; general impaired-driving laws; ",
  "no open container law) are not shown; see Table S4 for all probabilities. ",
  "The No RCL class is not shown. ",
  key_text, "."
)

fig2 <- (lt2 + lt3 + lt4) +
  plot_layout(nrow = 1) +
  plot_annotation(
    title   = "Figure 2. Item-response probabilities of recreational cannabis law provisions by latent class",
    caption = paste0(note_text),   # no str_wrap(); the textbox wraps it
    theme   = theme(
      plot.title   = element_text(size = 12, face = "bold"),
      plot.caption = element_textbox_simple(
        size = 7.5, color = "gray20", lineheight = 1.15,
        width = unit(1, "npc"),      # full figure width
        halign = 0,
        margin = margin(t = 10)
      ),
      plot.caption.position = "plot"
    )
  )


fig2

ggsave(
  filename = file.path(dir_figures, "Figure2_ItemEndorsementProbs.pdf"),
  plot     = fig2,
  width    = 15,
  height   = 7.5,
  units    = "in",
  device   = cairo_pdf
)

