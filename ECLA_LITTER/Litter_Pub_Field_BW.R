####okay getting back in the swing of this field litter data experiment
###ECLA Litter Depth Analysis####

library(tidyverse)
library(lme4)
library(broom.mixed)


##load in data 
setwd("~/ECLA/Litter_Update_files/NCBG/ECLA_LITTER")
ECLA_Lit <- read_csv("ECLA_Litter_Sites_Combined.csv") %>%
  mutate(
    site = as.factor(site),
    transect = as.factor(transect),
    year = as.factor(year),
    seedling_pres = as.numeric(seedling_pres),
    average_depth_litter = as.numeric(average_depth_litter)
  ) %>%
  # Remove rows missing either the response or main predictor
  drop_na(seedling_pres, average_depth_litter)


ECLA_Seedlings <- subset(ECLA_Lit, average_seedling_depth != "#DIV/0!")


cover_plot1 <- ggplot(ECLA_Lit, aes(average_depth_litter, seedling_number, color= litter_type))+geom_point()
cover_plot1
##oh right, litter type wasn't all that important 

#what does this look like if we look at p/a?
cover_plot2 <- ggplot(ECLA_Lit, aes(average_depth_litter, seedling_pres))+geom_jitter(aes(color=site))+xlab("Depth of Litter")
cover_plot2


##binomial for impacts of depth of litter on seedling presence


#comparing site as fixed effect and random effect
litter_bi_siteran <- glmer(
  seedling_pres ~ average_depth_litter + year + (1 | site / transect),
  data = ECLA_Lit,
  family = binomial(link = "logit")
)
##uh oh having trouble with singularity problems with year as a random effect, 
##had to move it over to a fixed effect
litter_bi_site_fixed <- glmer(
  seedling_pres ~ average_depth_litter + year + site+ (1 | transect),
  data = ECLA_Lit,
  family = binomial(link = "logit")
)
litter_bi_site_fixed_1 <- glm(
  seedling_pres ~ average_depth_litter + year+site ,
  data = ECLA_Lit,
  family = binomial(link = "logit")
)
summary(litter_bi_siteran)
summary(litter_bi_site_fixed)
summary(litter_bi_site_fixed_1)
#site as fixed effect is singular... with transect as a random effect, dropping transects and random effects alltogether

AIC(litter_bi_siteran, litter_bi_site_fixed, litter_bi_site_fixed_1)

##dropping random effects altogether seem to perform best. much to think on...

##okay let's try visualizing that
pred_grid <- expand_grid(
  average_depth_litter = seq(
    min(ECLA_Lit$average_depth_litter, na.rm = TRUE),
    max(ECLA_Lit$average_depth_litter, na.rm = TRUE),
    length.out = 100
  ),
  site = levels(factor(ECLA_Lit$site)),
  year = factor("2023", levels = levels(factor(ECLA_Lit$year)))
)


preds <- predict(litter_bi_site_fixed_1, newdata = pred_grid, type = "link", se.fit = TRUE)

pred_grid <- pred_grid %>%
  mutate(
    prob = plogis(preds$fit),
    lower_ci = plogis(preds$fit - 1.96 * preds$se.fit),
    upper_ci = plogis(preds$fit + 1.96 * preds$se.fit)
  )


ggplot() +
  geom_jitter(
    data = ECLA_Lit,
    aes(x = average_depth_litter, y = seedling_pres, color = site),
    height = 0.04, width = 0, alpha = 0.4, size = 1.8
  ) +
  geom_ribbon(
    data = pred_grid,
    aes(x = average_depth_litter, ymin = lower_ci, ymax = upper_ci, fill = site),
    alpha = 0.15
  ) +
  geom_line(
    data = pred_grid,
    aes(x = average_depth_litter, y = prob, color = site),
    linewidth = 1.1
  ) +
  labs(
    x = "Average Litter Depth (cm)",
    y = "Probability of Seedling Presence",
    color = "Site",
    fill = "Site"
  ) +
  theme_bw()

