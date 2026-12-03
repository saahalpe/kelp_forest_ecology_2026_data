rm(list = ls())
setwd("~/Desktop/Prelim Urchin Kelp Data (11.8.2026)")
library('tidyverse')
library('dplyr')
library('pwr')
library('janitor')
library('ggplot2')
library('googlesheets4')
library('betareg')
library('emmeans')
librarian::shelf(viridis, janitor, betareg, hrbrthemes, ggpubr, emmeans, googlesheets4, janitor, pwr, dplyr, tidyverse)


#load data
benthic <- read_sheet("https://docs.google.com/spreadsheets/d/1xivguVxttXVC1Yz83h3K8c41RDC9AEV4739YHuQfYyk/edit?gid=1088361403#gid=1088361403", 
                      sheet = "urchin_survey") %>% janitor::clean_names()

kelp <- read_sheet("https://docs.google.com/spreadsheets/d/1xivguVxttXVC1Yz83h3K8c41RDC9AEV4739YHuQfYyk/edit?gid=0#gid=0",
                   sheet = "kelp_survey") %>% janitor::clean_names()

dissection <- read_sheet("https://docs.google.com/spreadsheets/d/1Wp6LemJsfO6sMovPOI-i-HT8lBvW8MMFQt_WZnWKsFw/edit?gid=0#gid=0",
                   sheet = "dissection") %>% janitor::clean_names()


################################################################################
#build dissection data
dissect_build1 <- dissection%>%
                  mutate(location = ifelse(meter_mark %in% c("190", "185", "180"),
                         "transition", "persistent"))

#build urchin swath data
urchin_build1 <- benthic%>%
                mutate(location = ifelse(meter_mark %in% c("190", "185", "180"),
                         "transition", "persistent"))
#build kelp swath data
kelp_build1 <- kelp%>%
              mutate(location = ifelse(meter_mark %in% c("190", "185", "180"),
                         "transition", "persistent"),
                     segment_num = ifelse(transect_segment == "1-10", "10",
                                          ifelse(transect_segment == "10-20", "20", "30")))


################################################################################

#set theme
my_theme <-  theme(axis.text=element_text(size=12, color = "black"),
                   axis.text.y = element_text(angle = 90, hjust = 0.5, color = "black"),
                   axis.title=element_text(size=12, color = "black"),
                   plot.tag=element_text(size=10, color = "black"),
                   plot.title =element_text(size=12, face="bold", color = "black"),
                   # Gridlines
                   panel.grid.major = element_blank(),
                   panel.grid.minor = element_blank(),
                   panel.background = element_blank(),
                   axis.line = element_line(colour = "black"),
                   # Legend
                   legend.key = element_blank(),
                   legend.background = element_rect(fill=alpha('blue', 0)),
                   legend.key.height = unit(1, "lines"),
                   legend.text = element_text(size = 10, color = "black"),
                   legend.title = element_text(size = 11, color = "black"),
                   #legend.spacing.y = unit(0.75, "cm"),
                   #facets
                   strip.background = element_blank(),
                   strip.text = element_text(size = 12 ,face="bold", color ="black"),
)

################################################################################
#plot GSI by location and species
p1 <- ggplot(dissect_build1, aes(x=location, y=gsi_index, fill = location))+
        geom_boxplot() + 
  #scale_fill_viridis(discrete = TRUE, alpha = 0.6) + 
  scale_fill_manual(values = c("transition" = "#e6b400", "persistent" =  "#0B6643")) +
  geom_jitter(color="black", size = 0.4, alpha = 0.9) + 
  labs(y = "Gonadosomatic Index",
       x = "Location")+
  theme_bw()+
  my_theme
 
p1

p2 <- ggplot(dissect_build1, aes(x=location, y=gsi_index, fill = location))+
      geom_boxplot()+
      facet_wrap(~species) +
  #scale_fill_viridis(discrete = TRUE, alpha = 0.6) + 
  scale_fill_manual(values = c("transition" = "#e6b400", "persistent" =  "#0B6643")) +
  geom_jitter(color="black", size = 0.4, alpha = 0.9) + 
  labs(y = "Gonadosomatic Index",
       x = "Location")+
  theme_bw()+
  my_theme
p2

#plot urchin size by location and species

p3 <- ggplot(urchin_build1, aes(x=location, y=size_cm, fill = location))+
    geom_boxplot() +
  #scale_fill_viridis(discrete = TRUE, alpha = 0.6) + 
  scale_fill_manual(values = c("transition" = "#e6b400", "persistent" =  "#0B6643")) + 
  geom_jitter(color="black", size = 0.4, alpha = 0.9) + 
  labs(y = "Urchin Test Size",
       x = "Location") +
  theme_bw()+
  my_theme
p3

p4 <- ggplot(urchin_build1, aes(x=location, y=size_cm, fill = location))+
      geom_boxplot()+
      facet_wrap(~species) + 
  #scale_fill_viridis(discrete = TRUE, alpha = 0.6) + 
  scale_fill_manual(values = c("transition" = "#e6b400", "persistent" =  "#0B6643")) +
  geom_jitter(color="black", size = 0.4, alpha = 0.9) + 
  #ggpubr::stat_compare_means(
    #comaparisons = list(c("persistent", "transition")), 
    #method = "t.test", 
    #label = "p.signif"
  #)+
  labs(y = "Urchin Test Size",
       x = "Location") +
  theme_bw()+
  my_theme
p4

#plot kelp count by location
hist(kelp$macro_stipe_count)

p <- ggplot(data = kelp, aes(x = meter_mark, y = macro_stipe_count))+
  geom_boxplot(aes(fill = meter_mark, group = meter_mark))
p

p1 <- ggplot(data = kelp_build1 %>%
               filter(macro_stipe_count < 60), aes(x = location, y = macro_stipe_count))+
  scale_fill_manual(values = c("transition" = "#e6b400", "persistent" =  "#0B6643")) +
  geom_boxplot(aes(fill = location)) + 
  geom_jitter(color = "black", size=0.4, alpha=0.9)+
  labs(y = "Kelp Stipe Count",
       x = "Location") +
  theme_bw() + 
  my_theme
p1


p2 <- ggplot(data = kelp_build1, aes(x= macro_stipe_count)) + 
  geom_histogram(binwidth = 10, fill = "#4682B4", color = "white") +
  labs(y = "Frequency",
       x = "Kelp Stipe Count") +
  theme_bw() +
  my_theme
p2

p3 <- ggplot(data = kelp_build1, aes(x= macro_stipe_count)) + 
  geom_histogram(binwidth = 10, fill = "#4682B4", color = "white") +
  facet_wrap(~location) +
  labs(y = "Frequency",
       x = "Kelp Stipe Count") +
  theme_bw() +
  my_theme
p3


g1 <- ggplot(kelp_den, aes(y = kelp_stipe_den, fill = location)) + 
  geom_boxplot() +
  scale_fill_manual(values = c("transition" = "#e6b400", "persistent" =  "#0B6643")) +
  labs(y = "Mean Kelp Density (per m^2)", x = "Location") +
  theme_bw() +
  my_theme
g1

g2 <- ggplot(kelp_den, aes(y = kelp_stipe_t, fill = location)) + 
  geom_boxplot() +
  scale_fill_manual(values = c("transition" = "#e6b400", "persistent" =  "#0B6643")) +
  labs(y = "Kelp Stipe Count", x = "Location") +
  theme_bw() +
  my_theme
g2

g3 <- ggplot(kelp_den, aes(y = kelp_ind_t, fill = location)) + 
  geom_boxplot() +
  scale_fill_manual(values = c("transition" = "#e6b400", "persistent" =  "#0B6643")) +
  labs(y = "Kelp Individual Count", x = "Location") +
  theme_bw() +
  my_theme
g3

g1 <- g1 + theme(axis.title.x = element_blank())
g2 <- g2 + theme(axis.title.x = element_blank())
g3 <- g3 + theme(axis.title.x = element_blank())

ggpubr::ggarrange(g1, g2, g3, nrow=1, common.legend = TRUE) 
 

#the range of plant sizes are the same between p and t but there is a much larger frequency of small plants in t
################################################################################
#model to test gonad significance
gsi_mod1 <- lm(gsi_index ~ location * species, data = dissect_build1)

summary(gsi_mod1)
anova(gsi_mod1)
emm <- emmeans::emmeans(gsi_mod1, ~ location | species)
pairs(emm, adjust="tukey")

gsi_mod2 <- lm(gsi_index ~ species, data = dissect_build1)

anova(gsi_mod2)

gsi_mod3 <- lm(gsi_index ~ behavior, data = dissect_build1)

anova(gsi_mod3)

#model to test kelp density significance
kelp_mod1 <- lm(macro_stipe_count ~ location, data = kelp_build1)

summary(kelp_mod1)
anova(kelp_mod1)

kelp_mod2 <- lm(number_individuals ~ location, data = kelp_build1)

summary(kelp_mod2)

#density

kelp_den <- kelp_build1%>%
          group_by(location, transect, segment_num) %>%
          dplyr::summarise(kelp_stipe_den = mean(macro_stipe_count),
                           kelp_ind_den = mean(number_individuals),
                           kelp_stipe_t = sum(macro_stipe_count),
                           kelp_ind_t = sum(number_individuals))


#model to test urchin swath data
urchin_mod1 <- lm(size_cm ~ location * species, data = urchin_build1)

summary(urchin_mod1)
anova(urchin_mod1)


#size and location
t.test(size_cm ~ location, data = subset(urchin_build1, species == "purple"))
t.test(size_cm ~ location, data = subset(urchin_build1, species == "red"))



#behavior and location using dissection data
with(subset(dissect_build1, species == "Purple"), fisher.test(table(behavior, location)))

with(subset(dissect_build1, species == "Red"), fisher.test(table(behavior, location)))

chisq.test(table(dissect_build1$behavior, dissect_build1$location))
with(subset(dissect_build1, species == "Purple"), chisq.test(table(dissect_build1$behavior, dissect_build1$location)))

with(subset(dissect_build1, species == "Red"), chisq.test(table(dissect_build1$behavior, dissect_build1$location)))
#not significant

################################################################################
#Effect coding
model_glm <- glm(gsi_index ~ location * species + behavior * location + species
                 * behavior, family = quasibinomial(link = "logit"), data = dissect_build1)


dissect_build1$species  <- factor(dissect_build1$species,  levels = c("Red", "Purple"))
dissect_build1$behavior <- factor(dissect_build1$behavior, levels = c("Exposed", "Concealed"))
dissect_build1$location <- factor(dissect_build1$location, levels = c("transition", "persistent"))


mod3 <- glm(gsi_index ~ species + behavior + species * behavior + location 
            + species * location + behavior * location, data = dissect_build1,
            #family = quasibinomial(link = "logit")
            family = gaussian(link = "identity")
            )

summary(mod3)

################################################################################
# All main effects and two-way interactions; no three-way interaction
#fixed_formula <- gsi_index ~ (species + behavior + location)^2

#fit <- betareg(fixed_formula, data = dissect_build1, link = "logit", type = "ML")

#summary(fit)
################################################################################
#residual plot
#plot_df <- data.frame(location = dissect_build1$location,
                      #residual = residuals(mod3, type = "response"))

#ggplot(plot_df, aes(x=location, y = residual))+
  #geom_boxplot()+
  #geom_hline(yintercept = 0, linetype = "dashed")+
  #labs(x= "Location", y = "Residual for GSI")+
  #theme_classic()
################################################################################
#dont use this graph, response variable
#plot(loc_emm, comparisons = "TRUE")
################################################################################
#Estimated GSI mean vs location plot
loc_emm <- emmeans(mod3, ~location, mode = "response")

emm.df <- data.frame(loc_emm)

ggplot(emm.df, aes(x = location, y = emmean))+
  geom_pointrange(aes(ymin = lower.CL, ymax = upper.CL))+
  labs(x = "Location", y = "Gonadosomatic Index")+
  theme_classic() +
  my_theme
#we have to interpret the relationship between these means within the context of
#the model considering all the factors
