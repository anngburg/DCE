install.packages("svglite")
library(tidyverse)
library(svglite)

Daten_DCE <- read_csv("DatenDCE_final.csv")

Daten_DCE_noNAs <- Daten_DCE %>% filter(!is.na(psychStudis_dich))

data_long_DCE <- Daten_DCE_noNAs %>% pivot_longer(cols = c("SD_Alter", "PHQ4_Sum", "PHQ2_Sum", "GAD2_Sum", "WHO5_MW", "MHSAS_MW", "DepSter_Lit_MW", "DepSter_Mis_MW", 
                                                     "KÜ_int_MW", "KÜ_ext_MW", "Digi_KoKo_MW", "Digi_DVB_MW", "Digi_Erst_MW", "Digi_Sich_MW", "Digi_Prob_MW",
                                                     "SEK27_MW", "NEO_Off_MW", "Rang_Wartezeit", "Rang_Kontaktaufn", "Rang_Medium", "Rang_Frequenz", "Rang_Flexibilität"
), names_to = "Variable", 
values_to = "Value") %>% select(Variable, Value, psychStudis_dich)

facetPlot <- ggplot(data_long_DCE, aes(x=as.factor(psychStudis_dich), y=Value, color = as.factor(psychStudis_dich), fill = as.factor(psychStudis_dich)))+
  geom_jitter(alpha = 0.2, size = 2)+
  geom_boxplot(alpha = 0.5, size = 1)+
  stat_summary(fun.y = mean, geom = "point", shape = 21, size = 3)+
  stat_boxplot(geom ="errorbar", width = 0.4, linewidth = 1)+
  facet_wrap(~ Variable, ncol=4, scales="free_y") + # Create a grid with three columns
  labs(title="\nVergleich der erhobenen Konstrukte nach Teilstichprobe\n",
       x="",
       y="Skalenwert",
       color="Teilstichproben",
       fill="Teilstichproben")+
  scale_color_discrete(label=c("1" = "Psychologie Studierende\n(n = 96)\n",
                               "2" = "Übrige Teilnehmende\n(n = 112)\n"
  )) + 
  scale_fill_discrete(label=c("1" = "Psychologie Studierende\n(n = 96)\n",
                              "2" = "Übrige Teilnehmende\n(n = 112)\n"
  )) +
  theme_light()+
  theme(axis.text.x=element_blank(),
        panel.spacing=unit(1, "lines"),
        plot.title = element_text(size = 40, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.y = element_text(size = 30, color = "grey40"),
        axis.title.y = element_text(size = 34, color = "grey40"),
        legend.title =element_text(size = 34, color = "grey40", face = "bold"),
        legend.text = element_text(size = 34, color = "grey40"),
        legend.position = "inside",
        legend.position.inside = c(.87,.110),
        legend.key.spacing.y = unit(10, "pt"),
        strip.text = element_text(size = 30))

#print(facetPlot)

ggsave("FacetPlot.svg", facetPlot, width = 30, height = 45)
