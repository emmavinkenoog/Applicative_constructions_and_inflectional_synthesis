# load packages
library(dplyr)
library(ggplot2)
library(tidyr)
library(openxlsx)
library(lme4)

# step 1: relation between inflectional synthesis and presence of applicative
# load in synthesis data
syn <- read.delim("22A.txt", skip = 6) %>%
  select(wals.code, cpw = description)
glimpse(syn)
unique(syn$cpw)
# add simplified synthesis column
syn <- syn %>% mutate(synthesis =
                case_when(cpw %in% c("0-1 category per word",
                                     "2-3 categories per word") ~ "low",
                          cpw %in% c("4-5 categories per word",
                                     "6-7 categories per word") ~ "average",
                          cpw %in% c("8-9 categories per word",
                                     "10-11 categories per word",
                                     "12-13 categories per word") ~ "high"))

# load in applicative data
app <- read.delim("109A.txt", skip = 6) %>%
  select(wals.code, app_type = description)
glimpse(app)
unique(app$app_type)
# add simplified applicative column
app <- app %>% mutate(applicative =
                        case_when(
                          app_type == "No applicative construction" ~ "N",
                          TRUE ~ "Y"))

# merge datasets, only keep languages present in both
syn_app <- inner_join(syn, app, by = "wals.code")

# load in language metadata
meta <- read.csv("languages.csv") %>%
  select(wals.code = ID, glottocode = Glottocode, language_name = Name,
         country_code = Country_ID, macroarea = Macroarea, latitude = Latitude,
         longitude = Longitude, genus = Genus, family = Family)

# merge metadata with dataset, reorder columns
syn_app_met <- left_join(syn_app, meta, by = "wals.code")
syn_app_met <- syn_app_met %>% select(wals.code, glottocode, language_name,
                                      country_code, latitude, longitude,
                                      macroarea, genus, family, cpw, synthesis,
                                      app_type, applicative)
glimpse(syn_app_met)


# create barplot
barplot <- ggplot(syn_app_met, aes(synthesis, fill = applicative)) +
  geom_bar(position = "fill", width = 0.8) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Inflectional synthesis and presence of applicative",
       x = "Inflectional synthesis",
       y = "Percentage of languages",
       fill = "Applicative") +
  scale_x_discrete(limits = c("low", "average", "high"),
                   labels = c("Low", "Average", "High")) +
  scale_fill_discrete(limits = c("Y", "N"),
                      labels = c("Yes", "No")) +
  theme_minimal()
barplot

# chi-square test
FT <- table(syn_app_met$synthesis, syn_app_met$applicative)
FT
chisq.test(FT)
chisq.test(FT)$residuals
# significance is mostly caused by low frequency of applicative + low synthesis
# check percentages for more insight
prop.table(FT, margin = 2)
prop.table(FT, margin = 1)
# if a language has an applicative, it will have average synthesis 65.2%
# of the time and high synthesis 28.3% of the time
# if a language has average synthesis, it will have an applicative 45.5%
# of the time, if it has high synthesis, it will have an applicative 52%
# of the time

# create 2x2 table for average/high vs. low synthesis
FT_2x2 <- table(syn_app_met$synthesis == "low", syn_app_met$applicative)
FT_2x2
rownames(FT_2x2) <- c("average/high", "low")
prop.table(FT_2x2, margin = 2)
# if a language has an applicative, it will have average or high syntesis
# 93.5% of the time
prop.table(FT_2x2, margin = 1)
# if a language has average or high synthesis, it will have an applicative
# 47.3% of the time
# seems one-way implication: applicative -> average/high synthesis

# get significance with binomial tests
# get baseline: what proportion has average/high synthesis
baseline_syn <-
  sum(syn_app_met$synthesis %in% c("average", "high")) / nrow(syn_app_met)
# get baseline: what proportion has applicative
baseline_app <- sum(syn_app_met$applicative == "Y") / nrow(syn_app_met)
# get numbers for binomial tests
n_applicative <- sum(syn_app_met$applicative == "Y")
x_both <- sum(syn_app_met$applicative == "Y" & syn_app_met$synthesis %in%
  c("average", "high"))
n_high_avg <- sum(syn_app_met$synthesis %in% c("average", "high"))

# implication applicative --> average/high synthesis
binom.test(x_both, n_applicative, p = baseline_syn, alternative = "greater")
# significant
# implication average/high synthesis --> applicative
binom.test(x_both, n_high_avg, p = baseline_app, alternative = "greater")
# not significant

# mixed effects model to control for areal effects
model_data <- syn_app_met
model_data_edit <- model_data %>%
  mutate(
    synthesis_binary = case_when(
      synthesis %in% c("low") ~ 0,
      synthesis %in% c("average", "high") ~ 1
    ),
    applicative_factor = case_when(
      applicative %in% c("Y") ~ "Y",
      applicative %in% c("N") ~ "N")
  ) %>%
  mutate(
    applicative_factor = factor(applicative_factor, levels = c("N", "Y")),
    macroarea_group = as.factor(macroarea),
    genus_group = as.factor(genus)
  )

model <- glmer(
    synthesis_binary ~ applicative_factor + (1 | macroarea_group),
    data = model_data_edit, 
    family = binomial(link = "logit"),
  )
summary(model)
# still significant


# step 2: relation between inflectional synthesis and roles of applied arguments
# load in data on non-benefactive roles of applied arguments
app_semantics_part <- read.delim("109B.txt", skip = 6) %>%
  select(wals.code, roles = description)
# filter out languages without applicative
app_semantics_part <-  app_semantics_part %>%
  filter(roles != "No applicative construction")
# add in info on benefactive, inner join so inconsistent language is out
app_semantics <- app_semantics_part %>%
  inner_join(app, by = "wals.code") %>% select(wals.code, app_type, roles)
glimpse(app_semantics)
# create variable with all role info
unique(app_semantics$app_type)
unique(app_semantics$roles)
app_semantics <- app_semantics %>%
  mutate(roles_full = case_when(
    app_type %in% c("Benefactive object; both bases",
                    "Benefactive object; only transitive") ~ "benefactive",
    app_type %in% c("Benefactive and other; both bases",
                     "Benefactive and other; only transitive") &
      roles == "No other roles (= Only benefactive)" ~ "benefactive",
    app_type %in% c("Benefactive and other; both bases",
                    "Benefactive and other; only transitive") &
      roles == "Instrument" ~ "benefactive, instrument",
    app_type %in% c("Benefactive and other; both bases",
                    "Benefactive and other; only transitive") &
      roles == "Locative" ~ "benefactive, locative",
    app_type %in% c("Benefactive and other; both bases",
                    "Benefactive and other; only transitive") &
      roles == "Instrument and locative" ~ "benefactive, instrument, locative",
    app_type %in% c("Non-benefactive object; both bases",
                    "Non-benefactive object; only intransitive",
                    "Non-benefactive object; only transitive") &
      roles == "Instrument" ~ "instrument",
    app_type %in% c("Non-benefactive object; both bases",
                    "Non-benefactive object; only intransitive",
                    "Non-benefactive object; only transitive") &
      roles == "Locative" ~ "locative",
    app_type %in% c("Non-benefactive object; both bases",
                    "Non-benefactive object; only intransitive",
                    "Non-benefactive object; only transitive") &
      roles == "Instrument and locative" ~ "instrument, locative",
  ))
# filter out languages with only a role other than ben, loc, ins
app_semantics <- app_semantics %>%
  filter(!is.na(roles_full))
unique(app_semantics$roles_full)
# create variable for each role separately
app_semantics <- app_semantics %>%
  mutate(benefactive = case_when(
    roles_full %in% c("benefactive", "benefactive, locative",
                      "benefactive, instrument",
                      "benefactive, instrument, locative") ~ "Y",
    TRUE ~ "N"),
    instrument = case_when(
      roles_full %in% c("benefactive, instrument, locative",
                        "benefactive, instrument", "instrument") ~ "Y",
    TRUE ~ "N"),
    locative = case_when(
      roles_full %in% c("benefactive, instrument, locative",
                        "benefactive, locative", "locative",
                        "instrument, locative") ~ "Y",
    TRUE ~ "N"))

# keep only WALS variable and individual variables and merge with database
app_semantics <- app_semantics %>% select(wals.code, roles, benefactive,
                                          instrument, locative)
syn_app_roles_met <- inner_join(syn_app_met, app_semantics, by = "wals.code")

# add variable for number of roles
syn_app_roles_met <- syn_app_roles_met %>%
  mutate(
    role_count = rowSums(across(c(benefactive, locative, instrument),
                                ~ .x == "Y")))

# create bar plots of roles across synthesis levels
facet_flipped_data <- syn_app_roles_met %>%
  pivot_longer(cols = c(benefactive, locative, instrument), 
               names_to = "Role", 
               values_to = "Presence") %>%
  count(synthesis, Role, Presence) %>%
  group_by(synthesis, Role) %>%
  mutate(percentage = n / sum(n)) %>%
  filter(Presence == "Y") %>%
  mutate(synthesis = factor(synthesis, levels = c("low", "average", "high")))

barplots_roles <- ggplot(
  facet_flipped_data, aes(x = Role, y = percentage,fill = Role)) +
  geom_bar(stat = "identity", width = 0.8) +
  facet_wrap(~ synthesis, 
             labeller = labeller(synthesis = c(low = "Low synthesis", 
                                               average = "Average synthesis", 
                                               high = "High synthesis"))) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_x_discrete(labels = c("benefactive" = "Ben", 
                              "instrument" = "Ins", 
                              "locative" = "Loc")) +
  labs(
    title = "Presence of semantic roles across synthesis levels",
    x = "Semantic role",
    y = "Percentage of languages"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
barplots_roles

# Fisher's test
table_ben <- table(syn_app_roles_met$synthesis, syn_app_roles_met$benefactive)
table_ins <- table(syn_app_roles_met$synthesis, syn_app_roles_met$instrument)
table_loc <- table(syn_app_roles_met$synthesis, syn_app_roles_met$locative)
table_ben
table_ins
table_loc
fisher.test(table_ben, simulate.p.value = TRUE)
fisher.test(table_ins, simulate.p.value = TRUE)
fisher.test(table_loc, simulate.p.value = TRUE)
# all not significant

# create bar plots of number of roles across synthesis levels
nroles_plot_data <- syn_app_roles_met %>%
  count(synthesis, role_count) %>%
  group_by(synthesis) %>%
  mutate(percentage = n / sum(n)) %>%
  mutate(synthesis = factor(synthesis, levels = c("low", "average", "high"))) %>%
  mutate(role_count = as.factor(role_count))

barplots_nroles <- ggplot(
  nroles_plot_data, aes(x = role_count, y = percentage, fill = role_count)) +
  geom_bar(stat = "identity", width = 0.8) +
  facet_wrap(~ synthesis, 
             labeller = labeller(synthesis = c(low = "Low synthesis", 
                                               average = "Average synthesis", 
                                               high = "High synthesis"))) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(
    title = "Number of semantic roles across synthesis levels",
    x = "Number of semantic roles",
    y = "Percentage of languages"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
barplots_nroles

# table
nroles_table <- table(syn_app_roles_met$synthesis, syn_app_roles_met$role_count)
nroles_table

# Kendall's tau
syn_app_roles_met <- syn_app_roles_met %>%
  mutate(synthesis_rank = case_when(
    synthesis == "low" ~ 1,
    synthesis == "average" ~ 2,
    synthesis == "high" ~ 3
  ))
cor.test(syn_app_roles_met$synthesis_rank, 
         syn_app_roles_met$role_count, 
         method = "kendall")
# not significant

# step 3: relation between inflectional synthesis and applicative bases
# filter out languages without applicative
syn_app_met_app_only <- syn_app_met %>%
  filter(applicative == "Y")
# add base column
unique(syn_app_met_app_only$app_type)
syn_app_base_met <- syn_app_met_app_only %>%
  mutate(base = case_when(
    app_type == "Non-benefactive object; only intransitive" ~ "intransitive",
    app_type %in% c("Benefactive and other; only transitive",
                    "Benefactive object; only transitive",
                    "Non-benefactive object; only transitive") ~ "transitive",
    TRUE ~ "both"))

# create bar plots of bases across synthesis levels
base_plot_data <- syn_app_base_met %>%
  count(synthesis, base) %>%
  group_by(synthesis) %>%
  mutate(percentage = n / sum(n)) %>%
  mutate(synthesis = factor(synthesis, levels = c("low", "average", "high"))) %>%
  mutate(base = factor(base, 
                       levels = c("intransitive", "transitive", "both"), 
                       labels = c("Intr", "Tr", "Both")))

barplots_base <- ggplot(
  base_plot_data, aes(x = base, y = percentage, fill = base)) +
  geom_bar(stat = "identity", width = 0.8) +
  facet_wrap(~ synthesis, 
             labeller = labeller(synthesis = c(low = "Low synthesis", 
                                               average = "Average synthesis", 
                                               high = "High synthesis"))) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(
    title = "Possible verbal bases across synthesis levels",
    x = "Verbal base",
    y = "Percentage of languages"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
barplots_base

# fisher's test
table_base <- table(syn_app_base_met$base, syn_app_base_met$synthesis)
table_base
fisher.test(table_base)
# not significant


# create one database with all info
data <- syn_app_met %>% 
  left_join(select(syn_app_base_met, wals.code, base), by = "wals.code") %>%
  left_join(select(
    syn_app_roles_met, wals.code, roles, benefactive, instrument, locative,
    role_count), by = "wals.code")

write.xlsx(data, "database_app_syn.xlsx")
