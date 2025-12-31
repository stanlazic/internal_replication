library(tidyverse)
library(ggplot2)
library(cowplot)
library(relaimpo)
library(marginaleffects)

d <- read.csv("lifespan_data.csv", stringsAsFactors = TRUE) %>%
  mutate(treatment = factor(treatment, levels = c("Control", "17aE2")))


## fit full model with interaction
m1 <- lm(age ~ site * treatment, data = d)

## check residuals
par(mfrow = c(2, 2))
plot(m1)

## ANOVA results (Table 1)
car::Anova(m1, type = "II")

## effects and 95% CI by site for plotting
res_by_site <- as.data.frame(avg_comparisons(m1, variables = "treatment", by = "site"))


## Figure 2
p1 <- ggplot(d, aes(x = treatment, y = age)) +
  geom_boxplot(aes(fill = treatment, alpha = 0.3), outlier.shape = NA) +
  geom_jitter(aes(color = treatment), size = 1.5, width = 0.15, shape = 1) +
  facet_wrap(~site) +
  ylim(0, 1500) +
  theme_bw() +
  theme(legend.position = "none") +
  labs(x = "", y = "Lifespan (Days)") +
  scale_fill_manual(values = c("#CD853F", "steelblue")) +
  scale_color_manual(values = c("grey30", "grey30")) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  ggtitle("Lifespan by site and treatment")



## plot coef and 95% CI
p2 <- ggplot(res_by_site, aes(x = estimate, y = site)) +
  geom_point(size = 3) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2) +
  theme_bw() +
  labs(x = ~Mean ~ "(± 95% CI)" ~ lifespan ~ increase ~ "in" ~ "17aE2" ~ treatment ~ "(Days)", y = "Site") +
  scale_x_continuous(limits = c(-100, 250)) +
  theme(legend.position = "none") +
  ggtitle("Effect size by site")



pdf("Fig2.pdf", height = 6, width = 6)
plot_grid(p1, p2,
  labels = (c("A", "B")), ncol = 1, align = "v", axis = "l",
  rel_heights = c(2, 1)
) +
  theme(plot.margin = unit(c(0.2, 0.2, 0.2, 0.2), "cm"))
dev.off()



## function to calculate relative factor importance
calc_prop_var <- function(model) {
  imp <- booteval.relimp(boot.relimp(model, rela = TRUE, type = "lmg", b = 10000))
  ## extract key results
  imp_results <- data.frame(prop_var = imp@lmg, lower = c(imp@lmg.lower), upper = c(imp@lmg.upper))
  row.names(imp_results) <- gsub(".lmg", "", rownames(imp@mark))
  return(imp_results)
}

## bootstrapping takes ~20 seconds
imp_results <- calc_prop_var(m1)

## capitalize predictor names for plotting
rownames(imp_results) <- c("Site", "Site:Treatment", "Treatment")

## Figure 3
pdf("Fig3.pdf", height = 3.5, width = 3.5)
ggplot(imp_results, aes(x = reorder(row.names(imp_results), -prop_var), y = prop_var)) +
  geom_point() +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
  ylim(0, 1) +
  theme_bw() +
  labs(x = "Predictor", y = "Proportion of variance explained") +
  ggtitle("Relative importance of factors")
dev.off()
