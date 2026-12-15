### Figure plots of data related to figure 2 ###


# Import libraries --------------------------------------------------------

library(tidyverse)
library(ggtext)
library(ggbeeswarm)
library(ggpubr)
library(patchwork)
library(magick)
library(cowplot)

# import clean data -------------------------------------------------------

# fetus data set
model_weights <- readRDS("Data/Clean_data/model_weights.rds")

# fgr data set
model_fgr <- readRDS("Data/Clean_data/model_fgr.rds")

# models outputs
models_output <- readRDS("Code/Results/fig2_model_outputs.rds")


# helpers -----------------------------------------------------------------

inf_cols <- c("#fee5d9", "#fcae91", "#fb6a4a", "#cb181d")

# import functions
source("Code/Utils/functions.R")


# fetal weight ------------------------------------------------------------

fig1 <- ggplot(model_weights, aes(x = infection, y = fetal_weight, color = infection)) +
  model_layers("fetal weight", sub = FALSE, legend = FALSE) +
  labs(x = NULL, y = "Fetal weight (g)") +
  scale_color_manual(values = inf_cols) +
  scale_y_continuous(limits= c(0.4, 1.6), breaks= seq(0.4, 1.6, by= 0.3),
                     expand = c(0,0)) +
  theme_fig() +
  ggpubr::stat_pvalue_manual(
    brackets(models_output, "fetal weight", "pbnk65-", c(1.37, 1.45, 1.53)),
    label = "p_label", tip.length = 0.01, label.size = 5)


# placental weight --------------------------------------------------------

fig2 <- ggplot(model_weights, aes(x = infection, y = placenta_weight, color = infection)) +
  model_layers("placental weight", sub = FALSE, legend = FALSE) +
  labs(x = NULL, y = "Placental weight (mg)") +
  scale_color_manual(values = inf_cols) +
  scale_y_continuous(limits= c(20, 170), breaks= seq(20, 170, by= 30),
                     expand = c(0,0)) +
  theme_fig() +
  ggpubr::stat_pvalue_manual(
    brackets(models_output, "placental weight", "pbnk65-", c(140, 150, 160)),
    label = "p_label", tip.length = 0.01, label.size = 5)


# fw/pw ratio -------------------------------------------------------------

fig3 <- ggplot(model_weights, aes(x = infection, y = ratio, color = infection)) +
  model_layers("fw/pw ratio", sub = FALSE, legend = FALSE) +
  labs(x = NULL, y = "Fw/Pw ratio (g/g)") +
  scale_color_manual(values = inf_cols) +
  scale_y_continuous(limits= c(5, 25), breaks= seq(5, 25, by= 5),
                     expand = c(0,0)) +
  theme_fig() +
  ggpubr::stat_pvalue_manual(
    brackets(models_output, "fw/pw ratio", "pbnk65-", c(20, 22, 24)),
    label = "p_label", tip.length = 0.01, label.size = 5)


# fetal growth restriction (FGR) ------------------------------------------

# density plot
fig4 <- ggplot(model_fgr, aes(x = fetal_weight, color = infection)) +
  geom_density(linewidth = 1) +
  geom_vline(xintercept = unique(model_fgr$percentile_5),
             linetype = "dashed", linewidth = 0.8) +
  labs(x = "Fetal weight (g)", y = "Density") +
  scale_color_manual(name = NULL, values = c("black", inf_cols[2:4])) +
  scale_y_continuous(expand = c(0, 0)) +
  scale_x_continuous(limits = c(0.5, 1.5), breaks = seq(0.5, 1.5, by = 0.2),
                     expand = c(0.02, 0)) +
  theme_bw() +
  theme(panel.grid = element_blank(),
        legend.text = element_text(size = 13),
        legend.position = "inside",
        legend.position.inside = c(0.975, 0.975),
        legend.justification = c(1, 1),
        axis.title = element_text(size = 20),
        axis.text  = element_text(size = 16))

# get model prob and CI
emm_fgr <- get_emm(models_output, "fgr") 

# prob plot
fig5 <- ggplot(emm_fgr, aes(x = infection, y = estimate, color = infection)) +
  geom_pointrange(aes(ymin = lower.CL, ymax = upper.CL),
                  size = 0.9, linewidth = 1, show.legend = FALSE) +
  labs(x = NULL, y = "Predicted probability") +
  scale_color_manual(values = c("black", inf_cols[2:4])) +  
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1)
  ) +
  theme_fig() +
  ggpubr::stat_pvalue_manual(
    brackets(models_output, "fgr", "pbnk65-", c(0.4, 0.55, 0.8)),
    label = "p_label", tip.length = 0.01, label.size = 5)


# fetal viability ---------------------------------------------------------

viab_tbl <- model_weights %>%
  dplyr::count(infection, fetal_viability) %>%
  dplyr::group_by(infection) %>%
  dplyr::mutate(percent    = n / sum(n) * 100,
                text_label = ifelse(fetal_viability == "no", paste0(n, "/", sum(n)), "")) %>%
  dplyr::ungroup()


fig7 <- ggplot(viab_tbl, aes(x = infection, y = percent, fill = fetal_viability)) +
  geom_col(width = 0.9, color = "black") +
  labs(x = NULL, y = "Percentage of fetuses (%)") +
  scale_fill_manual(name = NULL, breaks = c("no", "yes"),
                    values = c("black", "#ffffff"),
                    labels = c("Non-viable", "Viable")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20),
                     expand = c(0, 0)) +
  theme_fig() +
  theme(legend.position = "top", legend.text = element_text(size = 13)) +
  geom_text(aes(label = text_label), position = position_stack(vjust = 0.5),
            color = "white", size = 5)


# placental vascular space ------------------------------------------------

fig6 <- ggplot(model_weights, aes(x = infection, y = vascular_space, color = infection)) +
  model_layers("vascular space", sub = FALSE, legend = FALSE) +
  labs(x = NULL, y = "Placental vascular space (%)") +
  scale_color_manual(values = inf_cols) +
  scale_y_continuous(limits= c(25, 65), breaks= seq(25, 65, by= 10),
                     expand = c(0,0)) +
  theme_fig() +
  ggpubr::stat_pvalue_manual(
    brackets(models_output, "vascular space", "pbnk65-", c(55, 58, 61)),
    label = "p_label", tip.length = 0.01, label.size = 5)


# combine plots -----------------------------------------------------------

img <- magick::image_read("Images/Histology/he_lz_vs_fig2.png")

p_img <- cowplot::ggdraw() +
  cowplot::draw_image(img)

design <- "
ABC
DDE
FFG
FFH
"

plots <- list(fig1, fig2, fig3, fig4, fig5, p_img, fig6, fig7)

final <- patchwork::wrap_plots(plots, design = design,
                               heights = c(1, 1, 1, 1)) +
  patchwork::plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 36))



# ggsave("figure2.png", final,
#        width = 20, height = 22, units = "in", dpi = 300)

