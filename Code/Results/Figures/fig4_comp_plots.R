### Figure plots of data related to figure 4 ###


# Import libraries --------------------------------------------------------

library(tidyverse)
library(ggtext)
library(ggbeeswarm)
library(broom)
library(ggpubr)
library(emmeans)

# import clean data -------------------------------------------------------

# fetus data set
comp_weights <- readRDS("Data/Clean_data/comp_weights.rds")

# fgr data set
comp_fgr <- readRDS("Data/Clean_data/comp_fgr.rds")

# import models outputs
models_output <- readRDS("Code/Results/fig4_model_outputs.rds")


# helpers -----------------------------------------------------------------

# import functions
source("Code/Utils/functions.R")

sub_colors <- c("#005AB5", "#DC3220")


# fetal weight ------------------------------------------------------------

fig1 <- ggplot(comp_weights, aes(x = substrain, y = fetal_weight, color = infection)) +
  model_layers("fetal weight", sub = TRUE, legend = TRUE) +
  labs(x = NULL, y = "Fetal weight (g)") +
  scale_y_continuous(limits = c(0.7, 1.7), breaks = seq(0.7, 1.7, by = 0.2),
                     expand = c(0, 0)) +
  theme_fig() +
  theme(legend.position = "inside",
        legend.position.inside = c(0.75, 0.97),
        legend.direction = "horizontal",
        legend.text = element_text(size = 13)) +
  ggpubr::stat_pvalue_manual(
    brackets_sub(models_output, "fetal weight", c(1.56, 1.37)),
    label = "p_label", tip.length = 0.01, label.size = 5)

# placental weight --------------------------------------------------------

fig2 <- ggplot(comp_weights, aes(x = substrain, y = placenta_weight, color = infection)) +
  model_layers("placental weight", sub = TRUE, legend = FALSE) +
  labs(x = NULL, y = "Placental weight (mg)") +
  scale_y_continuous(limits = c(25, 225), breaks = seq(25, 225, by= 50),
                     expand = c(0,0)) +
  theme_fig() +
  ggpubr::stat_pvalue_manual(
    brackets_sub(models_output, "placental weight", c(200, 200)),
    label = "p_label", tip.length = 0.01, label.size = 5)


# fw/pw ratio -------------------------------------------------------------

fig3 <- ggplot(comp_weights, aes(x = substrain, y = ratio, color = infection)) +
  model_layers("fw/pw ratio", sub = TRUE, legend = FALSE) +
  labs(x = NULL, y = "Fw/Pw ratio (g/g)") +
  scale_y_continuous(limits = c(4, 20), breaks = seq(4, 20, by= 4),
                     expand = c(0,0)) +
  theme_fig() +
  ggpubr::stat_pvalue_manual(
    brackets_sub(models_output, "fw/pw ratio", c(18, 18)),
    label = "p_label", tip.length = 0.01, label.size = 5)


# fetal growth restriction (FGR) ------------------------------------------

# get fgr models ORs
fgr_or <- models_output$model_output[[which(models_output$model_name == "fgr")]] %>%
  broom.mixed::tidy(effects = "fixed", conf.int = TRUE, exponentiate = TRUE) %>%
  dplyr::filter(term %in% c("infectionyes", "substrainbj", "infectionyes:substrainbj")) %>%
  dplyr::mutate(
    term    = factor(term, levels = rev(c("infectionyes", "substrainbj",
                                          "infectionyes:substrainbj"))),
    p_label = scales::pvalue(p.value, accuracy = 0.001, add_p = TRUE))


# forest plot
fig4 <- ggplot2::ggplot(fgr_or, aes(x = estimate, y = term, color = term)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high),
                  size = 0.9, linewidth = 1, show.legend = FALSE) +
  scale_x_log10(
    breaks = c(0.0001, 0.001, 0.01, 0.1, 1, 10, 100, 1000),
    labels = c("0.0001", "0.001", "0.01", "0.1", "1", "10", "100", "1000")
  ) +
  scale_y_discrete(labels = c(
    "infectionyes" = "non-inf vs inf\n(in BNTac)",
    "substrainbj" = "BNTac vs BJ\n(non-inf)",
    "infectionyes:substrainbj" = "Interaction")) +
  scale_color_manual(values = c("infectionyes" = "#DC3220",
                                "substrainbj" = "#969696",
                                "infectionyes:substrainbj" = "black")) +
  labs(x = "Odds ratio (log scale)", y = NULL) +
  theme_bw() +
  theme(panel.grid = element_blank(),
        axis.title.x = element_text(size = 20),
        axis.text.y  = element_text(size = 14,
                                    angle = 90, 
                                    hjust = 0.5,
                                    vjust = 0.5),
        axis.text.x  = element_text(size = 16)) +
  geom_text(aes(label = p_label, x = estimate * 3),
            vjust = 1.55,
            size = 6,
            show.legend = FALSE
  ) +
  geom_text(aes(x = estimate * 1.25, label = round(estimate, 2)),
            position = position_nudge(y = 0.18),
            size = 6,
            show.legend = FALSE
  )



# get model prob and CI
fgr_emm <- get_emm(models_output, "fgr")

# predict prob plot
fig5 <- ggplot(fgr_emm,
       aes(x = infection, y = estimate, color = infection)) +
  geom_pointrange(aes(ymin = lower.CL, ymax = upper.CL),
                  size = 0.9, linewidth = 1, show.legend = FALSE) +
  facet_wrap(~ substrain, labeller = as_labeller(c(bntac = "C57BL/6NTac",
                                                   bj = "C57BL/6J"))) +
  scale_x_discrete(breaks = c("no", "yes"), labels = c("No", "Yes")) +
  scale_color_manual(values = sub_colors) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     limits = c(0, 1.1), breaks = seq(0, 1, by = 0.25),
                     expand = c(0, 0)) +
  labs(x = "Infection", y = "Predicted probability") +
  theme_bw() +
  theme(panel.grid = element_blank(),
        strip.text = element_text(size = 16),
        axis.title.y = element_text(size = 20),
        axis.title.x = element_text(size = 14),
        axis.text.y = element_text(size = 16),
        axis.text.x = element_text(size = 16)) +
  ggpubr::stat_pvalue_manual(
    brackets_facet(models_output, "fgr", c(0.9, 0.9)),
    label = "p_label", tip.length = 0.01, label.size = 5)


# vascular space ----------------------------------------------------------

fig6 <- ggplot(comp_weights, aes(x = substrain, y = vascular_space, color = infection)) +
  model_layers("vascular space", sub = TRUE, legend = FALSE) +
  labs(x = NULL, y = "Placental vascular space (%)") + 
  scale_y_continuous(limits = c(10, 70), breaks = seq(10, 70, by= 15),
                     expand = c(0,0)) +
  theme_fig() +
  ggpubr::stat_pvalue_manual(
    brackets_sub(models_output, "vascular space", c(60, 60)),
    label = "p_label", tip.length = 0.01, label.size = 5)


# fetal viability ---------------------------------------------------------

# contingency table
fv_contingency_tbl <- comp_weights %>%
  dplyr::filter(!is.na(fetal_viability)) %>% 
  dplyr::count(substrain, infection, fetal_viability) %>% 
  dplyr::group_by(substrain, infection) %>% 
  dplyr::mutate(percent    = n / sum(n) * 100,
                text_label = ifelse(fetal_viability == "no",
                                    paste0(n, "/", sum(n)), "")) %>%
  dplyr::ungroup()


# stacked bar plot
fig7 <- ggplot2::ggplot(
  fv_contingency_tbl, aes(x= infection, y= percent, fill= fetal_viability)) +
  geom_col(width= 0.8, color= "black") +
  facet_wrap(~ substrain, labeller = as_labeller(c(
    bntac= "C57BL/6NTac", bj= "C57BL/6J"))) +
  labs(x= "Infection", y= "Percentage of fetus (%)") +
  scale_x_discrete(breaks= c("no", "yes"),
                   labels= c("No", "Yes")) +
  scale_fill_manual(name= NULL,
                    breaks = c("no", "yes"),
                    values= c("black", "#ffffff"),
                    labels= c("Non-viable", "Viable")) +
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


# combine plots -----------------------------------------------------------

img <- magick::image_read("Images/Histology/he_lz_vs_fig4.png")
  
p_img <- cowplot::ggdraw() +
    cowplot::draw_image(img)


design2 <- "
AABBCC
DDDEEE
FFGGGG
HHGGGG
"

plots <- list(fig1, fig2, fig3, fig4, fig5, fig6, p_img, fig7)

final <- patchwork::wrap_plots(plots, design = design2,
                               heights = c(1, 1, 1, 1)) +
  patchwork::plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 36))


ggsave("figure4.png", final,
       width = 20, height = 22, units = "in", dpi = 300)

