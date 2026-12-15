############# Plots related to figure 1 ##############################


# Import libraries --------------------------------------------------------

library(tidyverse)
library(ggtext)
library(ggbeeswarm)
library(ggpubr)
library(patchwork)
library(magick)
library(cowplot)

# import clean data -------------------------------------------------------

# dams data set
model_dams <- readRDS("Data/Clean_data/model_dams.rds")

# pb18s data set
model_pb18s <- readRDS("Data/Clean_data/model_weights.rds") %>% 
  dplyr::select(mice_id, fetus_id, infection, pb18s) %>% 
  dplyr::filter(!is.na(pb18s))

# peripheral parasitemia data set
model_parasitemia <- readRDS("Data/Clean_data/model_parasitemia.rds")

# models outputs
models_output <- readRDS("Code/Results/fig1_model_outputs.rds")


# helpers -----------------------------------------------------------------

# infection colours
inf_cols <- c("#fee5d9", "#fcae91", "#fb6a4a", "#cb181d")

# check color blind safe
# colorspace::swatchplot(
#   Original = inf_cols,
#   Deutan = colorspace::deutan(inf_cols),
#   Protan = colorspace::protan(inf_cols),
#   Tritan = colorspace::tritan(inf_cols),
#   Gray = colorspace::desaturate(inf_cols))

# import functions
source("Code/Utils/functions.R")


# spleen weight -----------------------------------------------------------

fig1 <- ggplot(model_dams, aes(x = infection, y = spleen_w, fill = infection)) +
  descr_layers() +
  labs(x = NULL, y = "Spleen weight (mg)") +
  scale_fill_manual(values = inf_cols) +
  scale_y_continuous(limits = c(50, 450), breaks = seq(50, 450, by = 100),
                     expand = c(0, 0)) +
  theme_fig() +
  ggpubr::stat_pvalue_manual(
    brackets(models_output, "spleen weight", "pbnk65-", c(370, 400, 430)),
    label = "p_label", tip.length = 0.01, label.size = 5)


# peripheral parasitemia --------------------------------------------------

# pregnancy effect from the model
m_para <- models_output$model_output[[which(models_output$model_name == "peripheral parasitemia")]]
p_preg <- summary(m_para)$coefficients["pregyes", 4]

# map colors to facet
fill_map <- c(
  "no.pbnk65+"    = "#ffffff", "yes.pbnk65+"    = inf_cols[2],
  "no.pbnk65++"   = "#ffffff", "yes.pbnk65++"   = inf_cols[3],
  "no.pbnk65+++"  = "#ffffff", "yes.pbnk65+++"  = inf_cols[4])

# bracket only in the first panel
preg_brk <- tibble::tibble(
  infection = "pbnk65+",
  group1 = "no",
  group2 = "yes",
  p_label = scales::pvalue(p_preg, accuracy = 0.001, add_p = TRUE),
  y.position = 13)


fig2 <- ggplot(model_parasitemia,
               aes(x = preg, y = parasitemia,
                   fill = interaction(preg, infection))) +
  ggbeeswarm::geom_quasirandom(show.legend = FALSE, shape = 21,
                               size = 5, color = "black") +
  stat_summary(fun.data = ggpubr::mean_sd, geom = "errorbar",
               color = "black", width = 0.3, show.legend = FALSE) +
  stat_summary(fun = mean, geom = "crossbar", width = 0.5,
               color = "black", show.legend = FALSE) +
  facet_grid(~ infection) +
  labs(x = "Pregnancy", y = "Peripheral parasitemia (%)") +
  scale_x_discrete(breaks = c("no", "yes"), labels = c("no", "yes")) +
  scale_fill_manual(values = fill_map, guide = "none") +
  scale_y_continuous(limits = c(0, 15), breaks = seq(0, 15, by = 3),
                     expand = c(0, 0)) +
  theme_fig() +
  theme(strip.text   = element_text(size = 14),
        axis.title.x = element_text(size = 20)) +
  ggpubr::stat_pvalue_manual(preg_brk, label = "p_label",
                             tip.length = 0.01, label.size = 5)


# placental parasitemia (pb18s expression) --------------------------------

# non-infected has no pb18s data so reference is pbnk65+
fig3 <- ggplot(model_pb18s,
               aes(x = infection, y = pb18s, fill = infection)) +
  ggbeeswarm::geom_quasirandom(show.legend = FALSE, size = 5,
                               shape = 21, color = "black") +
  stat_summary(fun = mean, geom = "crossbar", width = 0.5,
               color = "black", show.legend = FALSE) +
  labs(x = NULL, y = bquote("pb18s mRNA (" * 2^{-Delta * Delta * Ct} * ")")) +
  scale_fill_manual(values = inf_cols[-1]) +
  scale_y_log10() +
  theme_fig() +
  ggpubr::stat_pvalue_manual(
    brackets(models_output, "pb18s expression", "pbnk65+", c(4, 4.5)),
    label = "p_label", tip.length = 0.01, label.size = 5)


# erithrocytes (RBC) ------------------------------------------------------

fig4 <- ggplot(model_dams, aes(x = infection, y = rbc, fill = infection)) +
  descr_layers() +
  labs(x = NULL, y = bquote("Red blood cells (x 10"^6*"/"*mu*"L)")) +
  scale_fill_manual(values = inf_cols) +
  scale_y_continuous(limits = c(4, 10), breaks = seq(4, 10, by = 2),
                     expand = c(0, 0)) +
  theme_fig() +
  ggpubr::stat_pvalue_manual(
    brackets(models_output, "erythrocytes", "pbnk65-", c(8.6, 9.1, 9.6)),
    label = "p_label", tip.length = 0.01, label.size = 5)


# hematocrite (HCT) -------------------------------------------------------

fig5 <- ggplot(model_dams, aes(x = infection, y = hct, fill = infection)) +
  descr_layers() +
  labs(x = NULL, y = "Hematocrit (%)") +
  scale_fill_manual(values = inf_cols) +
  scale_y_continuous(limits = c(23, 43), breaks = seq(23, 43, by = 5),
                     expand = c(0, 0)) +
  theme_fig() +
  ggpubr::stat_pvalue_manual(
    brackets(models_output, "hematocrite", "pbnk65-", c(39.2, 40.6, 42)),
    label = "p_label", tip.length = 0.01, label.size = 5)


# hemoglobin (HGB) --------------------------------------------------------

fig6 <- ggplot(model_dams, aes(x = infection, y = hgb, fill = infection)) +
  descr_layers() +
  labs(x = NULL, y = "Hemoglobin (g/dL)") +
  scale_fill_manual(values = inf_cols) +
  scale_y_continuous(limits = c(8, 16), breaks = seq(8, 16, by = 2),
                     expand = c(0, 0)) +
  theme_fig() +
  ggpubr::stat_pvalue_manual(
    brackets(models_output, "hemoglobin", "pbnk65-", c(13.7, 14.5, 15.3)),
    label = "p_label", tip.length = 0.01, label.size = 5)


# combining plots ---------------------------------------------------------

img <- magick::image_read("Images/Histology/model_mip_fig1.png")

p_img <- cowplot::ggdraw() +
  cowplot::draw_image(img)

design <- "AAA\nBCD\nEFG"

plots <- list(p_img, fig1, fig2, fig3, fig4, fig5, fig6)

final <- patchwork::wrap_plots(plots, design = design,
                               heights = c(1, 1, 1, 1)) +
  patchwork::plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 36))



# ggsave("figure1.png", final,
#        width = 20, height = 18, units = "in", dpi = 300)
