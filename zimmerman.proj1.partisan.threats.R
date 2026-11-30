## Project 1: Party Gap Dumbell Plot
## Prof. Cooper: QSS 17 / GOVT 16 
## Name: Ellie Zimmerman 
## Date: October 30th, 2026

## Loading Packages ----  
library(tidyverse)
library(ggimage)
library(ggtext) 
library(showtext)
library(cowplot)


## This script needs four files: ChicagoCouncil2025.csv, dems.png, reps.png, ind.png.

## Loading and Cleaning DataSet ---- 

fp_opinion <- read.csv("/Users/elliezimmerman/Desktop/26FQSS17/Project 1/Data/ChicagoCouncil2025.csv", na = c(" ", "NA", "Skipped"))

# fp_opinion <- read.csv(file.choose(), na = c(" ", "NA", "Skipped"))


## Threats
threat_levels <- c("Not an important threat",
                   "Important but not critical threat",
                   "Critical threat")

threat_vars <- c("Q5_6a", "Q5_8a", "Q5_10", "Q5_28b",
                 "Q5_20", "Q5_38b", "Q5_33", "Q5_3")

threat_lables <- c("immigrants", "climate", "terrorism", "nknukes", "irnukes", "globalecon", 
"is.pal", "usdem", "russia", "china", "uscorruption", "wartech")

threat_names <- c(immigrants   = "Immigrants and Refugees",
                  climate      = "Climate Change",
                  terrorism    = "International Terrorism",
                  globalecon   = "Global Economic Downturn",
                  is.pal       = "No Israel-Palestine Peace Agreement",
                  usdem        = "Weakening US democracy",
                  russia       = "Military power of Russia",
                  china        = "China as a World Power",
                  nknukes      = "North Korea's Nuclear Program",
                  irnukes      = "Iran's Nuclear Program",
                  uscorruption = "US Government Corruption",
                  wartech      = "Warfare Technological Advancements")

party_vars  <- c("Q1010", "Q1015", "Q1026") #Q1010 is just party id, others are leanings 

# Did not end up using this varible 
income_vars <- c("ppinc7")    
income_levels <- c("Under $10,000",
                   "$10,000 to $24,999",
                   "$25,000 to $49,999",
                   "$50,000 to $74,999",
                   "$75,000 to $99,999",
                   "$100,000 to $149,999",
                   "$150,000 or more")

## Basic Data wrangling ----
threats <- fp_opinion %>%
  select(party = "Q1010", income = "ppinc7", age = "ppage", 
        immigrants = "Q5_6a", climate = "Q5_8a", terrorism = "Q5_10",
          nknukes = "Q5_29", irnukes = "Q5_15", globalecon = "Q5_28b", 
           is.pal = "Q5_20", usdem = "Q5_38b", russia = "Q5_33" , china = "Q5_3",
           uscorruption = "Q5_46", wartech = "Q5_47") %>%
  mutate(across(all_of(threat_lables), ~factor(.x, levels = threat_levels, ordered = TRUE)), #all threat varibles have the same levels so doing them all at once
        income = factor(income, levels = income_levels, ordered = TRUE)) %>%
  pivot_longer(cols = threat_lables, names_to = "Threat.Type", values_to = "Threat.Level") %>%
drop_na(party)
class(threats)

# Just trying to look at distributions here
# Percentages of threat level by income
threat_percents_income <- threats %>%
  drop_na(Threat.Level) %>%                              
  group_by(Threat.Type, income) %>%    
  count(Threat.Level) %>%
  mutate(percent = n / sum(n) * 100) 
threat_percents_income 
# Percentages of threat level by party
threat_percents_party <- threats %>%
  drop_na(Threat.Level) %>%                              
  group_by(Threat.Type, party) %>%    
  count(Threat.Level) %>%
  mutate(percent = n / sum(n) * 100) %>%
  print(n = Inf)
threat_percents_party


## Plot ----- 

#adding fonts
font_add_google("Merriweather", "merri")
font_add_google("Lato", "lato")
showtext_auto()

#creating data frame
party_gap <- threats %>%
  drop_na(Threat.Level) %>%
  filter(party %in% c("Democrat", "Independent","Republican")) %>%
  group_by(Threat.Type, party) %>%
  summarize(pct = mean(Threat.Level == "Critical threat") * 100, .groups = "drop") %>%
  pivot_wider(names_from = party, values_from = pct) %>%
  mutate(Threat.Type = reorder(Threat.Type, abs(Republican - Democrat)),  #factor, reording by largest gaps
          gap = abs(Republican - Democrat),
          group = case_when(gap < 20 ~ "Gap under 20 points",
                           Democrat > Republican ~ "Higher among Democrats",
                           TRUE ~ "Higher among Republicans"),
          group = factor(group, levels = c("Higher among Democrats",
                                           "Higher among Republicans",
                                            "Gap under 20 points")))

party_gap <- party_gap %>%
  mutate(dem_icon = "/Users/elliezimmerman/Desktop/26FQSS17/Project 1/dems.png",
         rep_icon = "/Users/elliezimmerman/Desktop/26FQSS17/Project 1/reps.png",
         ind_icon = "/Users/elliezimmerman/Desktop/26FQSS17/Project 1/ind.png")

# party_gap <- party_gap %>%
#   mutate(dem_icon = file.choose(),
#          rep_icon = file.choose(),
#          ind_icon = file.choose())


# Creating dumbell plot
partisan_threats <- party_gap %>%
  filter(Threat.Type != "wartech") %>%
  ggplot(aes(y = Threat.Type)) +
  geom_segment(aes(x = Democrat, xend = Republican, yend = Threat.Type, color = group),
               linewidth = 2, alpha = 0.8) +
  scale_color_manual(values = c("Higher among Democrats"   = "#013976",
                                "Higher among Republicans" = "#d63647",
                                "Gap under 20 points"      = "#BDB9B1")) +
  geom_image(aes(x = Democrat, image = dem_icon), color = "#013976", size = 0.06) + #basically works like geom_point but allowed me to use fun icons instead!
  geom_image(aes(x = Republican, image = rep_icon), color = "#d63647", size = 0.06) +
  geom_image(aes(x = Independent, image = ind_icon), color = "#8d5928", size = 0.06) +
  scale_y_discrete(labels = threat_names) +
  scale_x_continuous(labels = function(x) paste0(x, "%")) +
  labs(title =  NULL, 
    x = "Share of respondents calling the issue a critical threat",
    y = NULL,
   color = NULL, 
   caption = str_wrap("Source: Chicago Council Survey 2025. 
   Questions asked respondents if they saw each issue as a critical threat, an important but not critical threat or not an important threat. 
   Respondents with other party identification are not shown.
   Percentages are unweighted and exclude respondents who skipped the question.", width = 110)
  )+
  annotate("text", x = 72, y = "china", hjust = 0, lineheight = 0.95,
           size = 4, color = "#6d5602", family = "serif", fontface = "italic",
           label = "Independents side with\nDemocrats on China") +
  annotate("text", x = 57, y = "russia", hjust = 0, lineheight = 0.95,
           size = 4, color = "#6d5602", family = "serif", fontface = "italic",
           label = "Independents side with\nRepublicans on Russia") +
  theme_minimal() +
  theme(
    text  = element_text(family = "serif") ,            
    plot.caption = element_text(hjust = 0, size = 8),
    axis.text  = element_text(colour = "#3D3935"),
    plot.caption.position = "plot",
    axis.text.y = element_text(size = 12),
    axis.text.x  = element_text(size = 12),
    axis.title.x = element_text(size = 14, margin = margin(t = 8)),
    legend.position = "top",
    legend.justification = "left",
    legend.location = "plot",
    legend.margin = margin(t = 0, b = 4, l = 0),
    legend.box.margin = margin(t = 0, l = 0),
    plot.background = element_rect(fill = "#f8eece", colour = NA),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "#dbd2b7", linewidth = 0.4),
    panel.grid.minor = element_blank(),
    plot.margin = margin(t = 0, r = 15, b = 5, l = 15)
  )
partisan_threats


#Making Header
dem_path <- "/Users/elliezimmerman/Desktop/26FQSS17/Project 1/dems.png"
rep_path <- "/Users/elliezimmerman/Desktop/26FQSS17/Project 1/reps.png"
ind_path <- "/Users/elliezimmerman/Desktop/26FQSS17/Project 1/ind.png"

header_labels <- tibble(
  x     = c(0.018, 0.157, 0.320, 0.505),   #putting in spacing to insert icons
  label = c("<span style='color:#013976'>Democrats,</span>",
            "<span style='color:#8d5928'>Independents,</span>",
            "<span style='color:#0A2240'>and</span> <span style='color:#d63647'>Republicans</span>",
            "<span style='color:#0A2240'>See Different Threats as Critical</span>"))

header <- ggplot() +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + #fixing spacing issues
  scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
  geom_richtext(data = header_labels,
                aes(x = x, y = 0.5, label = label),
                hjust = 0, fill = NA, label.color = NA,
                label.padding = unit(0, "lines"),
                size = 6, family = "serif", fontface = "bold") +
  geom_image(aes(x = 0.136, y = 0.52, image = dem_path), color = "#013976", by = "height", size = 0.55) +
  geom_image(aes(x = 0.299, y = 0.5, image = ind_path), color = "#8d5928", by = "height", size = 0.57) +
  geom_image(aes(x = 0.484, y = 0.5, image = rep_path), color = "#d63647", by = "height", size = 0.55) +
  theme_void() +
  theme(plot.background = element_rect(fill = "#f8eece", colour = NA),
        plot.margin = margin(5, 0, 0, 0))

# Putting it together with cowplot
final_plot <- plot_grid(header, partisan_threats, 
                        ncol = 1,
                        rel_heights = c(0.7, 9)) +
  theme(plot.background = element_rect(fill = "#f8eece", colour = NA))
final_plot

showtext_opts(dpi = 300)
ggsave("zimmermanproject1.png", final_plot, width = 12, height = 8, bg = "#f8eece")
