### Figure plots of data related to figure 3 ###


# Import libraries --------------------------------------------------------

library(tidyverse)
library(ggtext)
library(ggbeeswarm)
library(broom)
library(ggpubr)

# import clean data -------------------------------------------------------

# dams data set
comp_dams <- readRDS("Data/Clean_data/comp_dams.rds")

# parasitemia data set
comp_parasitemia <- readRDS("Data/Clean_data/comp_parasitemia.rds")

# pb18s data set
comp_weights <- readRDS("Data/Clean_data/comp_weights.rds") %>% 
  dplyr::select(substrain, mice_id, infection, pb18s) %>% 
  dplyr::filter(!is.na(pb18s))

# import models outputs
models_output <- readRDS("Code/Results/fig3_model_outputs.rds")


# helpers -----------------------------------------------------------------

# import functions
source("Code/Utils/functions.R")

sub_colors <- c("#005AB5", "#DC3220")
parasit_colors <- c("#af8dc3", "#7fbf7b")

# check color blind safe
# colorspace::swatchplot(
#   Original = sub_colors,
#   Deutan = colorspace::deutan(sub_colors),
#   Protan = colorspace::protan(sub_colors),
#   Tritan = colorspace::tritan(sub_colors),
#   Gray = colorspace::desaturate(sub_colors))



# peripheral parasitemia --------------------------------------------------

fig1 <- ggplot(comp_parasitemia,
               aes(x = preg, y = parasitemia, fill = preg)) +
  ggbeeswarm::geom_beeswarm(shape= 21, size= 4.5, color= "black",
                            dodge.width = 0.8, cex = 4,
                            show.legend = FALSE) +
  stat_summary(fun.data = ggpubr::mean_sd, geom = "errorbar",
               color = "black", width = 0.3,
               position = position_dodge(0.8), show.legend = FALSE) +
  stat_summary(fun = mean, geom = "crossbar", width = 0.5,
               color = "black",
               position = position_dodge(0.8), show.legend = FALSE) +
  labs(x = "Pregnant", y = "Peripheral parasitemia (%)") +
  scale_x_discrete(breaks= c("no", "yes"),
                   labels= c("No", "Yes")) +
  scale_fill_manual(values = parasit_colors) +
  facet_wrap(~ substrain, labeller = as_labeller(c("bntac"= "C57BL/6NTac",
                                                   "bj"= "C57BL/6J"))) +
  scale_y_continuous(limits = c(0, 15), breaks = seq(0, 15, by = 3),
                     expand = c(0, 0)) +
  theme_bw() +
  theme(panel.grid = element_blank(),
        strip.text = element_text(size= 16),
        axis.title.y = element_text(size = 20),
        axis.title.x = element_text(size = 14),
        axis.text.y = element_text(size= 16),
        axis.text.x = element_text(size= 16)) +
  ggpubr::stat_pvalue_manual(
    brackets_facet(models_output, "peripheral parasitemia", c(12.5, 12.5)),
    label = "p_label", tip.length = 0.01, label.size = 5)


# pb18s relative expression -----------------------------------------------

fig2 <- comp_weights %>%
  ggplot(aes(x = substrain, y = pb18s, fill = substrain)) +
  ggbeeswarm::geom_beeswarm(shape = 21, size = 4.5, color = "black",
                            cex = 4, show.legend = FALSE) +
  stat_summary(fun = mean, geom = "crossbar", width = 0.5,
               color = "black", show.legend = FALSE) +
  scale_fill_manual(values = parasit_colors) +
  labs(x = NULL, y = bquote("pb18s mRNA (" * 2^{-Delta * Delta * Ct} * ")")) +
  scale_x_discrete(limits = c("bntac", "bj"),
                   labels = c("C57BL/6NTac", "C57BL/6J")) +
  scale_y_log10() +
  theme_fig()


# red blood cells ---------------------------------------------------------

fig3 <- ggplot(comp_dams, aes(x = substrain, y = rbc, fill = infection)) +
  sub_descr_layers() +
  labs(x= NULL, y= bquote("Red blood cells (x 10"^6*"/"*mu*"L)")) +
  scale_y_continuous(limits = c(2, 14), breaks = seq(2, 14, by= 3),
                     expand = c(0,0)) +
  theme_classic() +
  theme(legend.direction = "horizontal",
        legend.position = c(0.75, 0.975),
        legend.text = element_text(size= 13),
        axis.title.y = element_text(size = 20),
        axis.text.y = element_text(size= 16),
        axis.text.x = element_text(size= 16)) +
  ggpubr::stat_pvalue_manual(brackets_sub(models_output,"erythrocytes",
                                          c(11.7, 11.7)),
                             xmin = "xmin", xmax = "xmax", label = "p_label",
                             tip.length = 0.01, label.size = 5)


# hematocrite -------------------------------------------------------------

fig4 <- ggplot(comp_dams, aes(x = substrain, y = hct, fill = infection)) +
  sub_descr_layers() +
  labs(x= NULL, y= "Hematocrite (%)") +
  scale_y_continuous(limits = c(10, 70), breaks = seq(10, 70, by= 15),
                     expand = c(0,0)) +
  theme_fig() +
  ggpubr::stat_pvalue_manual(brackets_sub(models_output,"hematocrite",
                                          c(60, 60)),
                             xmin = "xmin", xmax = "xmax", label = "p_label",
                             tip.length = 0.01, label.size = 5)


# hemoglobin --------------------------------------------------------------

fig5 <- ggplot(comp_dams, aes(x = substrain, y = hgb, fill = infection)) +
  sub_descr_layers() +
  labs(x= NULL, y= "Hemoglobin (g/dL)") +
  scale_y_continuous(limits = c(3, 23), breaks = seq(3, 23, by= 5),
                     expand = c(0,0)) +
  theme_fig() +
  ggpubr::stat_pvalue_manual(brackets_sub(models_output,"hemoglobin",
                                          c(21, 21)),
                             xmin = "xmin", xmax = "xmax", label = "p_label",
                             tip.length = 0.01, label.size = 5)


# combine plots -----------------------------------------------------------

img <- magick::image_read("Images/Histology/comp_mip_fig3.png")

p_img <- cowplot::ggdraw() +
  cowplot::draw_image(img)

design <- "
ABC
DEF
"

plots <- list(p_img, fig1, fig2, fig3, fig4, fig5)

final <- patchwork::wrap_plots(plots, design = design,
                               heights = c(1, 1, 1, 1)) +
  patchwork::plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 36))


# ggsave("figure3.png", final,
#        width = 20, height = 12, units = "in", dpi = 300)
