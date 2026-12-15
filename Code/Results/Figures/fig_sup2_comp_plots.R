### Figure plots of data related to sup figure 2 ###


# Import libraries --------------------------------------------------------

library(tidyverse)
library(ggtext)
library(ggbeeswarm)
library(broom)
library(ggpubr)
library(emmeans)

# import clean data -------------------------------------------------------

# dams data set
comp_dams <- readRDS("Data/Clean_data/comp_dams.rds")

# import models outputs
models_output <- readRDS("Code/Results/supfig2_model_outputs.rds")


# helpers -----------------------------------------------------------------

# import functions
source("Code/Utils/functions.R")

sub_colors <- c("#005AB5", "#DC3220")


# pre-term delivery (PTD) -------------------------------------------------

# contingency table
ptd_contingency_tbl <- comp_dams %>%
  dplyr::count(substrain, infection, ptd) %>% 
  dplyr::group_by(substrain, infection) %>% 
  dplyr::mutate(percent = n / sum(n) * 100,
                text_label = ifelse(ptd == "yes",
                                    paste0(n, "/", sum(n)), "")) %>%
  dplyr::ungroup()


fig1 <- ggplot2::ggplot(
  ptd_contingency_tbl, aes(x= infection, y= percent, fill= ptd)) +
  geom_col(width= 0.8, color= "black") +
  facet_wrap(~ substrain, labeller = as_labeller(c(
    bntac= "C57BL/6NTac", bj= "C57BL/6J"))) +
  labs(x= "Infection", y= "Percentage of dams (%)") +
  scale_x_discrete(breaks= c("no", "yes"),
                   labels= c("No", "Yes")) +
  scale_fill_manual(name= NULL,
                    breaks = c("no", "yes"),
                    values= c("#ffffff", "black"),
                    labels= c("C-section", "Pre-term delivery")) +
  scale_y_continuous(limits = c(0, 105), breaks = seq(0, 105, by= 20),
                     expand = c(0,0)) +
  theme_bw() +
  theme(panel.grid = element_blank(),
        strip.text = element_text(size= 16),
        legend.position = "top",
        legend.text = element_text(size= 13),
        axis.title.y  = element_text(size= 20),
        axis.title.x  = element_text(size= 14),
        axis.text.y = element_text(size= 16),
        axis.text.x = element_text(size= 16)) +
  geom_text(aes(label = text_label),
            position = position_stack(vjust = 0.5),
            color = "white",
            size = 5)


# spleen weight -----------------------------------------------------------

fig2 <- ggplot2::ggplot(comp_dams, aes(x = substrain, y = spleen_w, fill = infection)) +
  sub_descr_layers() +
  labs(x= NULL, y= "Spleen weight (mg)") +
  scale_y_continuous(limits = c(0, 400), breaks = seq(0, 400, by= 100),
                     expand = c(0,0)) +
  theme_fig() + 
  ggpubr::stat_pvalue_manual(brackets_sub(models_output,"spleen weight",
                                          c(340, 340)),
                             xmin = "xmin", xmax = "xmax", label = "p_label",
                             tip.length = 0.01, label.size = 5)


# leucocytes --------------------------------------------------------------


fig3 <- ggplot2::ggplot(comp_dams, aes(x = substrain, y = wbc, fill = infection)) +
  sub_descr_layers() + 
  labs(x= NULL, y= bquote("Leucocytes (x 10"^3*"/"*mu*"L)")) +
  scale_y_continuous(limits = c(0, 5), breaks = seq(0, 5, by= 1),
                     expand = c(0,0)) +
  theme_fig() + 
  ggpubr::stat_pvalue_manual(brackets_sub(models_output,"leucocytes",
                                        c(4.5, 4.5)),
                           xmin = "xmin", xmax = "xmax", label = "p_label",
                           tip.length = 0.01, label.size = 5)



# lin, gran and monocytes -------------------------------------------------

# wbc data set long
cells_long <- comp_dams %>%
  dplyr::select(substrain, mice_id, infection, lymph, gran, mon) %>%
  tidyr::pivot_longer(cols = c(lymph, gran, mon),
               names_to = c("cells"),
               values_to = c("values")) %>%
  dplyr::filter(!is.na(values)) %>%
  dplyr::mutate(cells = factor(cells,
                        levels = c("lymph", "gran", "mon")))


# labels
cells_labels <- c(
  "lymph" = "Lymphocytes", 
  "gran" = "Granulocytes", 
  "mon" = "Monocytes"
)

# brackets for the three facets (one model per cell type)
brk_cells <- tibble::tibble(
  cells = factor(c("lymph", "gran", "mon"), levels = levels(cells_long$cells)),
  model = c("lymphocytes", "granulocytes", "monocytes")) %>%
  dplyr::mutate(
    comp = purrr::map(
      model, ~ models_output$res[[which(
        models_output$model_name == .x)]]$comparisons)) %>%
  tidyr::unnest(comp) %>%
  dplyr::mutate(
    x_pos = as.numeric(factor(substrain, levels = c("bntac", "bj"))),
    xmin = x_pos - 0.2,
    xmax = x_pos + 0.2,
    group1 = "no", group2 = "yes",
    p_label = scales::pvalue(p.value, accuracy = 0.001, add_p = TRUE)) %>%
  dplyr::left_join(
    cells_long %>% dplyr::group_by(cells) %>%
      dplyr::summarise(y.position = max(values) * 1.08),
    by = "cells")


fig4 <- ggplot2::ggplot(cells_long, aes(x = substrain, y = values, fill = infection)) +
  sub_descr_layers() +
  facet_wrap(~ cells, scales = "free_y", labeller = as_labeller(cells_labels)) +
  labs(x= NULL, y= "Cells (%)") +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.08))) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(size = 20),
    axis.text = element_text(size= 16),
    strip.text = ggtext::element_markdown(size = 16)) +
  ggpubr::stat_pvalue_manual(brk_cells, label = "p_label",
                             xmin = "xmin", xmax = "xmax",
                             tip.length = 0.01, label.size = 5)


# combine plots -----------------------------------------------------------

design <- "
ABC
DDD
"

plots <- list(fig1, fig2, fig3, fig4)

final <- patchwork::wrap_plots(plots, design = design,
                               heights = c(1, 1, 1, 1)) +
  patchwork::plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 36))


# ggsave("supfig2.png", final,
#        width = 20, height = 12, units = "in", dpi = 300)

