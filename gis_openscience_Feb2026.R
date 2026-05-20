# Gesture Interpretation Study 
# Last Updated May 2026


# packages ----------------------------------------------------------------
library(dplyr)
library(tibble)
library(stringr)
library(openxlsx)
library(readr)
library(tidyr)
library(effectsize)
library(ggpattern)
library(cowplot)
library(forcats)
library(TOSTER)
library(QuantPsyc)
library(writexl)
library(purrr)
library(broom)
library(QuantPsyc)
library(DescTools)
library(irr)
library(sf)
library(ggplot2)

# Importing datasets ------------------------------------------------------

# Experiment 1
df_gis_exp1_raw <- read.csv("filepath/df_gis_exp1_raw_20230908.csv", header = FALSE)

# Experiment 2
df_gis_exp2_raw <- read.csv("filepath/df_gis_exp2_raw_20231106.csv", header = FALSE)
df_response_exp2_raw <- read.csv("filepath/gis12.14_response.csv", header = TRUE)
df_translation_irr <- read.csv("filepath/Gesture Interpretation Study Open response to code_coded_ZX_mlr irr.csv", header = TRUE)
df_response_irr <- read.csv("filepath/gis irr rw ty response 9.20 2.csv", header = TRUE)

# Experiment 3
df_gis_ger_usa_raw <- read.csv("filepath/df_gis_ger_usa_raw_20260205.csv", header = FALSE)


# Experiment 1, Table 1: descriptive stats -------------------------------------------------

names(df_gis_exp1_raw) <- as.character(df_gis_exp1_raw[1, ])
df_gis_exp1_raw <- df_gis_exp1_raw[-1, ]
df_gis_exp1_raw$`NA` <- NULL

df_gis_exp1_raw$participant_age <- as.integer(df_gis_exp1_raw$participant_age)
summary(df_gis_exp1_raw$participant_age)
sd(df_gis_exp1_raw$participant_age)

table(df_gis_exp1_raw$lan1_proficiency)
# if listing english as native/bilingual proficiency, treat as english  native speaker 
# two listed english as full professional proficiency
56/58
2/58

table(df_gis_exp1_raw$ethnicity)
2/58 # Black
7/58 # Latinx
21/58 # Asian (including Arab)
1/58 # American Indian
6/58 # mixed race
21/58 # white

table(df_gis_exp1_raw$care_exp)
table(df_gis_exp1_raw$year_of_study)
15/58
18/58
12/58
11/58
2/58


# Experiment 1, Table S1: generating count data and chi-square test -----------------

# PATCH 1: define df_gis_exp1_choice here so Table S1 runs top-to-bottom
# (definition was previously only at line ~201, after this chunk used it).
df_gis_exp1_choice <- df_gis_exp1_raw %>%
  dplyr::select(id, matches("choice"))

intent_by_video_counts <- df_gis_exp1_choice %>%
  pivot_longer(
    cols = -id,
    names_to = "col",
    values_to = "intent"
  ) %>%
  filter(!is.na(intent), intent != "") %>%
  mutate(
    video = str_extract(col, "^v\\d+")
  ) %>%
  filter(!is.na(video)) %>%
  count(video, intent, name = "n") %>%
  dplyr::select(video, intent, n) %>%
  pivot_wider(
    names_from  = intent,
    values_from = n,
    values_fill = 0
  ) %>%
  arrange(as.integer(str_remove(video, "^v")))

keep_videos <- c("v7", "v12", "v30", "v32", "v37")

intent_by_video_counts_5 <- intent_by_video_counts %>%
  dplyr::filter(video %in% keep_videos) %>%
  dplyr::arrange(match(video, keep_videos))

intent_by_video_counts_5 <- as.data.frame(intent_by_video_counts_5)
intent_by_video_counts_5 <- intent_by_video_counts_5 %>%
  dplyr::select(where(~ !all(.x == 0)))

intent_by_video_counts_5$pro <- intent_by_video_counts_5$`spontaneously providing information to Adult 2` + intent_by_video_counts_5$`spontaneously providing information to the parent`
intent_by_video_counts_5$`spontaneously providing information to Adult 2` <- NULL
intent_by_video_counts_5$`spontaneously providing information to the parent` <- NULL

intent_by_video_counts_5$dec <- intent_by_video_counts_5$`showing interest` + intent_by_video_counts_5$`directing Adult 2's attention to something` + intent_by_video_counts_5$`directing the parent's attention to something`
intent_by_video_counts_5$`showing interest` <- NULL 
intent_by_video_counts_5$`directing Adult 2's attention to something` <- NULL 
intent_by_video_counts_5$`directing the parent's attention to something` <- NULL
intent_by_video_counts_5$req <- intent_by_video_counts_5$`requesting Adult 2 to do something` + intent_by_video_counts_5$`requesting the parent to get something` 
intent_by_video_counts_5$`requesting Adult 2 to do something` <- NULL
intent_by_video_counts_5$`requesting the parent to get something`<- NULL
intent_by_video_counts_5$res <- intent_by_video_counts_5$`responding to Adult 2's question` + intent_by_video_counts_5$`responding to the parent's question`
intent_by_video_counts_5$`responding to Adult 2's question` <- NULL
intent_by_video_counts_5$`responding to the parent's question` <- NULL
intent_by_video_counts_5$ask <- intent_by_video_counts_5$`seeking information from the parent`
intent_by_video_counts_5$`seeking information from the parent`<- NULL

# video * intent association
mat <- as.matrix(intent_by_video_counts_5[, c("pro","dec","req","res","ask")])
rownames(mat) <- intent_by_video_counts_5$video
chisq.test(mat)

# chi-square goodness-of-fit per video

overall_p <- colSums(mat) / sum(mat)

gof <- lapply(1:nrow(mat), function(i){
  obs <- mat[i, ]
  exp <- sum(obs) * overall_p
  out <- chisq.test(x = obs, p = overall_p)  
  data.frame(video = intent_by_video_counts_5$video[i], X2 = unname(out$statistic), df = unname(out$parameter), p = out$p.value)
})


# Experiment 1, Table S1: chi-square test stats ----------------------------

gof <- do.call(rbind, gof)
gof$X2 <- round(gof$X2, 2)

gof <- gof %>%
  mutate(
    across(c(video), ~ case_when(
      str_detect(str_to_lower(as.character(.x)), "v7")  ~ "V-Elicited informative",
      str_detect(str_to_lower(as.character(.x)), "v12") ~ "V-Interrogative",
      str_detect(str_to_lower(as.character(.x)), "v30") ~ "V-Requestive",
      str_detect(str_to_lower(as.character(.x)), "v32") ~ "V-Expressive declarative",
      str_detect(str_to_lower(as.character(.x)), "v37") ~ "V-Spontaneous informative",
      TRUE ~ as.character(.x)
    ))
  )

gof <- gof %>%
  mutate(video = factor(video, levels = c(
    "V-Requestive",
    "V-Expressive declarative",
    "V-Spontaneous informative",
    "V-Elicited informative",
    "V-Interrogative"
  ))) %>%
  arrange(video)

# Experiment 2: Descriptive Stats of Confidence Scores ---------------------------

names(df_gis_exp2_raw) <- as.character(df_gis_exp2_raw[1, ])
df_gis_exp2_raw <- df_gis_exp2_raw[-1, ]
df_gis_exp2_raw$`NA` <- NULL

df_gis_exp2_raw <- df_gis_exp2_raw %>%
  mutate(across(matches("^v\\d+_conf_(req|dec|pro|res|ask)$"), as.integer))

summary(df_gis_exp2_raw$v30_conf_req)
summary(df_gis_exp2_raw$v30_conf_dec)
summary(df_gis_exp2_raw$v30_conf_pro)
summary(df_gis_exp2_raw$v30_conf_res)
summary(df_gis_exp2_raw$v30_conf_ask)

summary(df_gis_exp2_raw$v32_conf_req)
summary(df_gis_exp2_raw$v32_conf_dec)
summary(df_gis_exp2_raw$v32_conf_pro)
summary(df_gis_exp2_raw$v32_conf_res)
summary(df_gis_exp2_raw$v32_conf_ask)

summary(df_gis_exp2_raw$v37_conf_req)
summary(df_gis_exp2_raw$v37_conf_dec)
summary(df_gis_exp2_raw$v37_conf_pro)
summary(df_gis_exp2_raw$v37_conf_res)
summary(df_gis_exp2_raw$v37_conf_ask)

summary(df_gis_exp2_raw$v7_conf_req)
summary(df_gis_exp2_raw$v7_conf_dec)
summary(df_gis_exp2_raw$v7_conf_pro)
summary(df_gis_exp2_raw$v7_conf_res)
summary(df_gis_exp2_raw$v7_conf_ask)

summary(df_gis_exp2_raw$v12_conf_req)
summary(df_gis_exp2_raw$v12_conf_dec)
summary(df_gis_exp2_raw$v12_conf_pro)
summary(df_gis_exp2_raw$v12_conf_res)
summary(df_gis_exp2_raw$v12_conf_ask)

# Experiment 2, Table 2, Table S2: Percentage scores for each clip ---------------------------

df_gis_exp1_choice <- df_gis_exp1_raw %>%
  dplyr::select(id, matches("choice"))

# df_gis_exp1_choice: id + one column per video-clip choice (values = selected intent)
intent_by_video_pct <- df_gis_exp1_choice %>%
  pivot_longer(
    cols = -id,
    names_to = "col",
    values_to = "intent"
  ) %>%
  filter(!is.na(intent), intent != "") %>%
  mutate(
    # extract v1, v2, v3... from names like "v12_choice", "v12_choicen", etc.
    video = str_extract(col, "^v\\d+")
  ) %>%
  filter(!is.na(video)) %>%
  count(video, intent, name = "n") %>%
  group_by(video) %>%
  mutate(pct = 100 * n / sum(n)) %>%
  ungroup() %>%
  dplyr::select(video, intent, pct) %>%
  pivot_wider(
    names_from  = intent,
    values_from = pct,
    values_fill = 0
  ) %>%
  arrange(as.integer(str_remove(video, "^v")))

# write_xlsx(
#   x = list(intent_by_video_pct = intent_by_video_pct),
#   path = "intent_by_video_pct.xlsx"
# )

# importing manually formatted dataset (move to beginning section)
# PATCH 4: stale path — file actually lives under GIS paper/GIS_Infancy/GIS_Infancy_R1/
intent_by_all_video_pct_edit <- read.csv("filepath/intent_by_all_video_pct_edit.csv", header = FALSE)

intent_by_all_video_pct_edit <- intent_by_all_video_pct_edit %>%
  dplyr::select(where(~ !is.na(.x[1]) && .x[1] != ""))

new_names <- names(intent_by_all_video_pct_edit)
new_names[-1] <- as.character(unlist(intent_by_all_video_pct_edit[1, -1], use.names = FALSE))
intent_by_all_video_pct_edit <- intent_by_all_video_pct_edit[-1, ]
names(intent_by_all_video_pct_edit) <- new_names

intent_by_all_video_pct_edit <- intent_by_all_video_pct_edit %>%
  mutate(across(
    -V1,
    ~ ifelse(grepl("^\\s*-?\\d+(\\.\\d+)?\\s*$", .x),
             parse_number(.x),
             .x)
  ))

intent_by_all_video_pct_edit$declarative <- intent_by_all_video_pct_edit$`directing the parent's attention to something` + intent_by_all_video_pct_edit$`showing interest`

intent_by_all_video_pct_edit <- intent_by_all_video_pct_edit %>%
  rename(videoid = 1) %>%  # rename first column
  mutate(across(
    -videoid,
    ~ ifelse(is.na(.x) | .x == "", .x, paste0(.x, "%"))
  ))


# write_xlsx(
#   x = list(intent_by_all_video_pct_edit = intent_by_all_video_pct_edit),
#   path = "intent_by_video_pct.xlsx"
# )

# Experiment 2: descriptive stats ------------------------------------------------------------

df_gis_exp2_raw$participant_age <- as.integer(df_gis_exp2_raw$participant_age)
summary(df_gis_exp2_raw$participant_age)
sd(df_gis_exp2_raw$participant_age)
73/76
table(df_gis_exp2_raw$ethnicity)
42/76
5/76
3/76
15/76
10/76
1/76
table(df_gis_exp2_raw$care_exp)
table(df_gis_exp2_raw$year_of_study)
18/76
17/76
23/76
18/76

# V38 was included in the dataset but it was not prototypical, so left out of further analysis 

# only columns that are entirely numeric converted to numeric:
df_gis_exp2_raw <- df_gis_exp2_raw %>% mutate(across(everything(), ~ type.convert(as.character(.x), as.is = TRUE)))

# overall average number of intents selected:
mean((df_gis_exp2_raw$v7_totalintent + df_gis_exp2_raw$v12_totalintent + df_gis_exp2_raw$v30_totalintent +
        df_gis_exp2_raw$v32_totalintent + df_gis_exp2_raw$v37_totalintent)/5)
sd((df_gis_exp2_raw$v7_totalintent + df_gis_exp2_raw$v12_totalintent + df_gis_exp2_raw$v30_totalintent +
      df_gis_exp2_raw$v32_totalintent + df_gis_exp2_raw$v37_totalintent)/5)
summary(df_gis_exp2_raw$v7_totalintent)
summary(df_gis_exp2_raw$v12_totalintent)
summary(df_gis_exp2_raw$v30_totalintent)
summary(df_gis_exp2_raw$v32_totalintent)
summary(df_gis_exp2_raw$v37_totalintent)

# calculating the max between att and exp to be dec confidence level
df_gis_exp2_raw$v7_conf_dec <- pmax(df_gis_exp2_raw$v7_conf_exp, df_gis_exp2_raw$v7_conf_att)
df_gis_exp2_raw$v12_conf_dec <- pmax(df_gis_exp2_raw$v12_conf_exp, df_gis_exp2_raw$v12_conf_att)
df_gis_exp2_raw$v30_conf_dec <- pmax(df_gis_exp2_raw$v30_conf_exp, df_gis_exp2_raw$v30_conf_att)
df_gis_exp2_raw$v32_conf_dec <- pmax(df_gis_exp2_raw$v32_conf_exp, df_gis_exp2_raw$v32_conf_att)
df_gis_exp2_raw$v37_conf_dec <- pmax(df_gis_exp2_raw$v37_conf_exp, df_gis_exp2_raw$v37_conf_att)


# calculating how many participants assigned dec(larative) and some other option 
# these have to satisfy two criteria: dec != 0 and total (without dec) != 0

df_gis_exp2_raw$v30_choice_totalwithoutdec <- df_gis_exp2_raw$v30_choice_req + 
  df_gis_exp2_raw$v30_choice_pro + df_gis_exp2_raw$v30_choice_res + df_gis_exp2_raw$v30_choice_ask
df_gis_exp2_raw$v32_choice_totalwithoutdec <- df_gis_exp2_raw$v32_choice_req + 
  df_gis_exp2_raw$v32_choice_pro + df_gis_exp2_raw$v32_choice_res + df_gis_exp2_raw$v32_choice_ask
df_gis_exp2_raw$v37_choice_totalwithoutdec <- df_gis_exp2_raw$v37_choice_req + 
  df_gis_exp2_raw$v37_choice_pro + df_gis_exp2_raw$v37_choice_res + df_gis_exp2_raw$v37_choice_ask
df_gis_exp2_raw$v7_choice_totalwithoutdec <- df_gis_exp2_raw$v7_choice_req + 
  df_gis_exp2_raw$v7_choice_pro + df_gis_exp2_raw$v7_choice_res + df_gis_exp2_raw$v7_choice_ask
df_gis_exp2_raw$v12_choice_totalwithoutdec <- df_gis_exp2_raw$v12_choice_req + 
  df_gis_exp2_raw$v12_choice_pro + df_gis_exp2_raw$v12_choice_res + df_gis_exp2_raw$v12_choice_ask

# subset the dataset to include subjects where dec != 0 and total (without dec) != 0
df_exp2_total_v30double <- df_gis_exp2_raw[df_gis_exp2_raw$v30_choice_dec != 0 & df_gis_exp2_raw$v30_choice_totalwithoutdec != 0, ]
df_exp2_total_v32double <- df_gis_exp2_raw[df_gis_exp2_raw$v32_choice_dec != 0 & df_gis_exp2_raw$v32_choice_totalwithoutdec != 0, ]
df_exp2_total_v37double <- df_gis_exp2_raw[df_gis_exp2_raw$v37_choice_dec != 0 & df_gis_exp2_raw$v37_choice_totalwithoutdec != 0, ]
df_exp2_total_v7double <- df_gis_exp2_raw[df_gis_exp2_raw$v7_choice_dec != 0 & df_gis_exp2_raw$v7_choice_totalwithoutdec != 0, ]
df_exp2_total_v12double <- df_gis_exp2_raw[df_gis_exp2_raw$v12_choice_dec != 0 & df_gis_exp2_raw$v12_choice_totalwithoutdec != 0, ]

# then calculating double selection with dec included 
table(df_gis_exp2_raw$v30_totalintent)
(76-25)/76
dim(df_exp2_total_v30double)[1]/(76-25)

table(df_gis_exp2_raw$v32_totalintent)
(76-60)/76
dim(df_exp2_total_v32double)[1]/(76-60)

table(df_gis_exp2_raw$v37_totalintent)
(76-18)/76
dim(df_exp2_total_v37double)[1]/(76-18)

table(df_gis_exp2_raw$v7_totalintent)
(76-42)/76
dim(df_exp2_total_v7double)[1]/(76-42)

table(df_gis_exp2_raw$v12_totalintent)
(76-35)/76
dim(df_exp2_total_v12double)[1]/(76-35)


# Experiment 2, Table 3: calculating percentage scores for each clip -----------------------------

df_gis_exp2_choice <- df_gis_exp2_raw %>%
  dplyr::select(id, matches("^v(7|12|30|32|37)_choice_[A-Za-z]{3}$"))

intent_order <- c("req","dec","pro","res","ask")   # others will go last
video_order  <- c("v30","v32","v37","v7", "v12")

pct_by_video_intent <- df_gis_exp2_choice %>%
  pivot_longer(-id, names_to = "col", values_to = "val") %>%
  mutate(
    video  = str_extract(col, "^v\\d+"),
    intent = str_extract(col, "(?<=_choice_)[A-Za-z]{3}$"),
    val_num = suppressWarnings(as.numeric(as.character(val)))
  ) %>%
  group_by(video, intent) %>%
  summarise(
    pct_1 = 100 * mean(val_num == 1, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    video  = factor(video, levels = video_order, ordered = TRUE),
    intent = factor(intent, levels = c(intent_order, setdiff(sort(unique(intent)), intent_order)),
                    ordered = TRUE)
  ) %>%
  arrange(video, intent) %>%
  pivot_wider(names_from = intent, values_from = pct_1)

pct_by_video_intent <- pct_by_video_intent %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

pct_by_video_intent <- pct_by_video_intent %>%
  mutate(across(where(is.numeric), ~ paste0(formatC(.x, format = "f", digits = 2), "%")))


# Experiment 2, Table S3: T-tests within video clips ------------------------------------------------

paired_flag <- TRUE  # set FALSE if between-subject

# Define ALL comparisons you listed
tests_exp2_withinclips <- list(
  # V7: res
  v7_res_vs_ask = c("v7_conf_res",  "v7_conf_ask"),
  v7_res_vs_req = c("v7_conf_res",  "v7_conf_req"),
  v7_res_vs_dec = c("v7_conf_res",  "v7_conf_dec"),
  v7_res_vs_pro = c("v7_conf_res",  "v7_conf_pro"),
  
  # V12: ask
  v12_ask_vs_res = c("v12_conf_ask", "v12_conf_res"),
  v12_ask_vs_req = c("v12_conf_ask", "v12_conf_req"),
  v12_ask_vs_dec = c("v12_conf_ask", "v12_conf_dec"),
  v12_ask_vs_pro = c("v12_conf_ask", "v12_conf_pro"),
  
  # V30: req
  v30_req_vs_res = c("v30_conf_req", "v30_conf_res"),
  v30_req_vs_ask = c("v30_conf_req", "v30_conf_ask"),
  v30_req_vs_dec = c("v30_conf_req", "v30_conf_dec"),
  v30_req_vs_pro = c("v30_conf_req", "v30_conf_pro"),
  
  # V32: dec
  v32_dec_vs_res = c("v32_conf_dec", "v32_conf_res"),
  v32_dec_vs_ask = c("v32_conf_dec", "v32_conf_ask"),
  v32_dec_vs_req = c("v32_conf_dec", "v32_conf_req"),
  v32_dec_vs_pro = c("v32_conf_dec", "v32_conf_pro"),
  
  # V37: pro
  v37_pro_vs_res = c("v37_conf_pro", "v37_conf_res"),
  v37_pro_vs_ask = c("v37_conf_pro", "v37_conf_ask"),
  v37_pro_vs_req = c("v37_conf_pro", "v37_conf_req"),
  v37_pro_vs_dec = c("v37_conf_pro", "v37_conf_dec")
)

results_exp2_withinclips <- do.call(rbind, lapply(names(tests_exp2_withinclips), function(comp_name) {
  cols <- tests_exp2_withinclips[[comp_name]]
  x <- df_gis_exp2_raw[[cols[1]]]
  y <- df_gis_exp2_raw[[cols[2]]]
  
  # use complete pairs only
  cc <- complete.cases(x, y)
  x_cc <- x[cc]
  y_cc <- y[cc]
  
  tt <- t.test(x_cc, y_cc, paired = paired_flag)
  
  # Cohen's dz from raw paired differences
  diff <- x_cc - y_cc
  d_z <- mean(diff) / sd(diff)
  
  data.frame(
    comparison = comp_name,
    var1 = cols[1],
    var2 = cols[2],
    t = round(unname(tt$statistic), 2),
    d = round(d_z, 2),                 # <-- replaces df
    p = round(tt$p.value, 3),
    stringsAsFactors = FALSE
  )
}))

results_exp2_withinclips
results_exp2_withinclips$comparison <- NULL

results_exp2_withinclips <- results_exp2_withinclips %>%
  separate(var1, into = c("videoclip", "v1_conf", "v1_choice1"), sep = "_", remove = FALSE) %>%
  separate(var2, into = c("v2_clip1", "v2_conf", "v2_choice2"), sep = "_", remove = FALSE)
results_exp2_withinclips$var1 <- NULL
results_exp2_withinclips$var2 <- NULL
results_exp2_withinclips$v1_conf <- NULL
results_exp2_withinclips$v2_conf <- NULL
results_exp2_withinclips$v2_clip1 <- NULL

map_intent <- c(
  req = "requestive",
  dec = "expressive declarative",
  pro = "spontaneous informative",
  res = "elicited informative",
  ask = "interrogative"
)

results_exp2_withinclips <- results_exp2_withinclips %>%
  mutate(across(c(v1_choice1, v2_choice2),
                ~ recode(as.character(.x), !!!map_intent, .default = as.character(.x))))

results_exp2_withinclips <- results_exp2_withinclips %>%
  mutate(videoclip = paste0("V-", v1_choice1))


lvl <- c(
  "requestive",
  "expressive declarative",
  "spontaneous informative",
  "elicited informative",
  "interrogative"
)

results_exp2_withinclips <- results_exp2_withinclips %>%
  mutate(
    v1_choice1 = factor(v1_choice1, levels = lvl, ordered = TRUE),
    v2_choice2 = factor(v2_choice2, levels = lvl, ordered = TRUE)
  ) %>%
  arrange(v1_choice1, v2_choice2)

# V7: res
t.test(df_gis_exp2_raw$v7_conf_res, df_gis_exp2_raw$v7_conf_ask) #***
t.test(df_gis_exp2_raw$v7_conf_res, df_gis_exp2_raw$v7_conf_req) #***
t.test(df_gis_exp2_raw$v7_conf_res, df_gis_exp2_raw$v7_conf_dec) #***
t.test(df_gis_exp2_raw$v7_conf_res, df_gis_exp2_raw$v7_conf_pro) #***

# V12: ask
t.test(df_gis_exp2_raw$v12_conf_ask, df_gis_exp2_raw$v12_conf_res) #***
t.test(df_gis_exp2_raw$v12_conf_ask, df_gis_exp2_raw$v12_conf_req) #***
t.test(df_gis_exp2_raw$v12_conf_ask, df_gis_exp2_raw$v12_conf_dec) #***, dec higher
t.test(df_gis_exp2_raw$v12_conf_ask, df_gis_exp2_raw$v12_conf_pro) #***

# V30: req
t.test(df_gis_exp2_raw$v30_conf_req, df_gis_exp2_raw$v30_conf_res) #***
t.test(df_gis_exp2_raw$v30_conf_req, df_gis_exp2_raw$v30_conf_ask) #p=0.01*
t.test(df_gis_exp2_raw$v30_conf_req, df_gis_exp2_raw$v30_conf_dec) #***, dec higher
t.test(df_gis_exp2_raw$v30_conf_req, df_gis_exp2_raw$v30_conf_pro) #***

# V32: dec
t.test(df_gis_exp2_raw$v32_conf_dec, df_gis_exp2_raw$v32_conf_res) #***
t.test(df_gis_exp2_raw$v32_conf_dec, df_gis_exp2_raw$v32_conf_ask) #***
t.test(df_gis_exp2_raw$v32_conf_dec, df_gis_exp2_raw$v32_conf_req) #***
t.test(df_gis_exp2_raw$v32_conf_dec, df_gis_exp2_raw$v32_conf_pro) #***

# V37: pro
t.test(df_gis_exp2_raw$v37_conf_pro, df_gis_exp2_raw$v37_conf_res) #***
t.test(df_gis_exp2_raw$v37_conf_pro, df_gis_exp2_raw$v37_conf_ask) #***
t.test(df_gis_exp2_raw$v37_conf_pro, df_gis_exp2_raw$v37_conf_req) #***
t.test(df_gis_exp2_raw$v37_conf_pro, df_gis_exp2_raw$v37_conf_dec) #***, dec higher


# Experiment 2, Table S4: t-tests across video clips ------------------------------------------------

paired_flag <- TRUE  # set FALSE if between-subject

# UPDATED: across-clip comparisons within the SAME intent label
tests_exp2_acrossclips <- list(
  # res across clips
  v7_res_vs_v12_res = c("v7_conf_res",  "v12_conf_res"),
  v7_res_vs_v30_res = c("v7_conf_res",  "v30_conf_res"),
  v7_res_vs_v32_res = c("v7_conf_res",  "v32_conf_res"),
  v7_res_vs_v37_res = c("v7_conf_res",  "v37_conf_res"),
  
  # ask across clips
  v12_ask_vs_v7_ask  = c("v12_conf_ask", "v7_conf_ask"),
  v12_ask_vs_v30_ask = c("v12_conf_ask", "v30_conf_ask"),
  v12_ask_vs_v32_ask = c("v12_conf_ask", "v32_conf_ask"),
  v12_ask_vs_v37_ask = c("v12_conf_ask", "v37_conf_ask"),
  
  # req across clips
  v30_req_vs_v7_req  = c("v30_conf_req", "v7_conf_req"),
  v30_req_vs_v12_req = c("v30_conf_req", "v12_conf_req"),
  v30_req_vs_v32_req = c("v30_conf_req", "v32_conf_req"),
  v30_req_vs_v37_req = c("v30_conf_req", "v37_conf_req"),
  
  # dec across clips
  v32_dec_vs_v7_dec  = c("v32_conf_dec", "v7_conf_dec"),
  v32_dec_vs_v12_dec = c("v32_conf_dec", "v12_conf_dec"),
  v32_dec_vs_v30_dec = c("v32_conf_dec", "v30_conf_dec"),
  v32_dec_vs_v37_dec = c("v32_conf_dec", "v37_conf_dec"),
  
  # pro across clips
  v37_pro_vs_v7_pro  = c("v37_conf_pro", "v7_conf_pro"),
  v37_pro_vs_v12_pro = c("v37_conf_pro", "v12_conf_pro"),
  v37_pro_vs_v30_pro = c("v37_conf_pro", "v30_conf_pro"),
  v37_pro_vs_v32_pro = c("v37_conf_pro", "v32_conf_pro")
)

results_exp2_acrossclips <- do.call(rbind, lapply(names(tests_exp2_acrossclips), function(comp_name) {
  cols <- tests_exp2_acrossclips[[comp_name]]
  x <- df_gis_exp2_raw[[cols[1]]]
  y <- df_gis_exp2_raw[[cols[2]]]
  
  cc <- complete.cases(x, y)
  x_cc <- x[cc]
  y_cc <- y[cc]
  
  tt <- t.test(x_cc, y_cc, paired = paired_flag)
  
  diff <- x_cc - y_cc
  dz <- mean(diff) / sd(diff)   # Cohen's dz from raw data
  
  data.frame(
    comparison = comp_name,
    var1 = cols[1],
    var2 = cols[2],
    t = round(unname(tt$statistic), 2),
    d = round(dz, 2),
    p = round(tt$p.value, 3),
    stringsAsFactors = FALSE
  )
}))


map_intent <- c(
  req = "requestive",
  dec = "expressive declarative",
  pro = "spontaneous informative",
  res = "elicited informative",
  ask = "interrogative"
)

results_exp2_acrossclips <- results_exp2_acrossclips %>%
  mutate(
    across(comparison, ~ case_when(
      str_detect(.x, "req") ~ "Requestive",
      str_detect(.x, "dec") ~ "Expressive declarative",
      str_detect(.x, "pro") ~ "Spontaneous informative",
      str_detect(.x, "res") ~ "Elicited informative",
      str_detect(.x, "ask") ~ "Interrogative",
      TRUE ~ as.character(.x)
    ))
  )


results_exp2_acrossclips <- results_exp2_acrossclips %>%
  mutate(
    across(c(var1, var2), ~ case_when(
      str_detect(str_to_lower(as.character(.x)), "v7")  ~ "V-Elicited informative",
      str_detect(str_to_lower(as.character(.x)), "v12") ~ "V-Interrogative",
      str_detect(str_to_lower(as.character(.x)), "v30") ~ "V-Requestive",
      str_detect(str_to_lower(as.character(.x)), "v32") ~ "V-Expressive declarative",
      str_detect(str_to_lower(as.character(.x)), "v37") ~ "V-Spontaneous informative",
      TRUE ~ as.character(.x)
    ))
  )

lvl <- c(
  "V-Requestive",
  "V-Expressive declarative",
  "V-Spontaneous informative",
  "V-Elicited informative",
  "V-Interrogative"
)

results_exp2_acrossclips <- results_exp2_acrossclips %>%
  mutate(
    var2 = factor(var2, levels = lvl, ordered = TRUE),
    var1 = factor(var1, levels = lvl, ordered = TRUE)
  ) %>%
  arrange(var1, var2)

# write.xlsx(results_exp2_acrossclips, file = "t_test_results_exp2_acrossclips.xlsx", overwrite = TRUE)

# V7: res
t.test(df_gis_exp2_raw$v7_conf_res, df_gis_exp2_raw$v12_conf_res) #***
t.test(df_gis_exp2_raw$v7_conf_res, df_gis_exp2_raw$v30_conf_res) #***
t.test(df_gis_exp2_raw$v7_conf_res, df_gis_exp2_raw$v32_conf_res) #***
t.test(df_gis_exp2_raw$v7_conf_res, df_gis_exp2_raw$v37_conf_res) #***

# V12: ask
t.test(df_gis_exp2_raw$v12_conf_ask, df_gis_exp2_raw$v7_conf_ask) #***
t.test(df_gis_exp2_raw$v12_conf_ask, df_gis_exp2_raw$v30_conf_ask) #*0.019
t.test(df_gis_exp2_raw$v12_conf_ask, df_gis_exp2_raw$v32_conf_ask) #***
t.test(df_gis_exp2_raw$v12_conf_ask, df_gis_exp2_raw$v37_conf_ask) #***

# V30: req
t.test(df_gis_exp2_raw$v30_conf_req, df_gis_exp2_raw$v7_conf_req) #***
t.test(df_gis_exp2_raw$v30_conf_req, df_gis_exp2_raw$v12_conf_req) #p=0.01*
t.test(df_gis_exp2_raw$v30_conf_req, df_gis_exp2_raw$v32_conf_req) #***, dec higher
t.test(df_gis_exp2_raw$v30_conf_req, df_gis_exp2_raw$v37_conf_req) #nonsig, p = 0.11

# V32: dec
t.test(df_gis_exp2_raw$v32_conf_dec, df_gis_exp2_raw$v7_conf_dec) #***
t.test(df_gis_exp2_raw$v32_conf_dec, df_gis_exp2_raw$v12_conf_dec) #*.04
t.test(df_gis_exp2_raw$v32_conf_dec, df_gis_exp2_raw$v30_conf_dec) #~.07
t.test(df_gis_exp2_raw$v32_conf_dec, df_gis_exp2_raw$v37_conf_dec) #nonsig, 37 higher 

# V37: pro
t.test(df_gis_exp2_raw$v37_conf_pro, df_gis_exp2_raw$v7_conf_pro) #***
t.test(df_gis_exp2_raw$v37_conf_pro, df_gis_exp2_raw$v12_conf_pro) #***
t.test(df_gis_exp2_raw$v37_conf_pro, df_gis_exp2_raw$v30_conf_pro) #***
t.test(df_gis_exp2_raw$v37_conf_pro, df_gis_exp2_raw$v32_conf_pro) #***


# Experiment 2: median effect sizes for power analysis ----------------------------------------
df_exp2_cohend <- c(
    results_exp2_withinclips$d,
    results_exp2_acrossclips$d
  )

median(df_exp2_cohend)


# Experiment 2, Figure 2: bar graphs  ------------------------------------------------------------
# take the variables of interest
df_gis_exp2_protoconf <- dplyr::select(df_gis_exp2_raw, c("id", "v30_conf_req", "v30_conf_dec",  # PATCH 2a: dplyr:: to avoid MASS::select clash
                                                   "v30_conf_pro", "v30_conf_res", "v30_conf_ask",
                                                   "v32_conf_req", "v32_conf_dec", 
                                                   "v32_conf_pro", "v32_conf_res", "v32_conf_ask",
                                                   "v37_conf_req", "v37_conf_dec", 
                                                   "v37_conf_pro", "v37_conf_res", "v37_conf_ask",
                                                   "v7_conf_req", "v7_conf_dec", 
                                                   "v7_conf_pro", "v7_conf_res", "v7_conf_ask",
                                                   "v12_conf_req", "v12_conf_dec", 
                                                   "v12_conf_pro", "v12_conf_res", "v12_conf_ask"))


# create the intent variable = a factor variable with 6 levels 
# need to turn the wide format into long format 

df_protoconf_long_exp2 <- df_gis_exp2_protoconf %>%
  pivot_longer(cols = -id, 
               names_to = c("var", "group"),
               names_pattern = "(v[0-9]+_conf)_(.*)")
colnames(df_protoconf_long_exp2) <- c("id", "v_conf", "intent", "conf")
df_protoconf_long_exp2$conf[is.na(df_protoconf_long_exp2$conf)] <- 0

df_protoconf_long_exp2$intent <- as.factor(df_protoconf_long_exp2$intent)
df_protoconf_long_exp2$conf <- as.numeric(df_protoconf_long_exp2$conf)
# to preserve the id numbers, need to convert to character first 
df_protoconf_long_exp2$id <- as.character(df_protoconf_long_exp2$id)


## calculating summary stats for each intent 
# split the data frame by 'grouping_var' 
list_protoconf_long_exp2 <- split(df_protoconf_long_exp2, interaction(df_protoconf_long_exp2$intent, df_protoconf_long_exp2$v_conf))
# View(list_protoconf_long_exp2)
# create a summary function
summary_func <- function(df) {
  df %>%
    summarise(mean = mean(conf),
              se = sd(conf)/sqrt(n()),
              .groups = "drop")
}

# apply the summary function to each data frame in the list
list_protoconf_long_exp2_summary <- lapply(list_protoconf_long_exp2, summary_func)

# create a column in each list documenting the data frame name 

names_list <- names(list_protoconf_long_exp2_summary)

list_protoconf_long_exp2_summary <- lapply(names_list, function(name) {
  df <- list_protoconf_long_exp2_summary[[name]]
  df$intent.q <- name
  return(df)
})

# Preserve the names of the list
names(list_protoconf_long_exp2_summary) <- names_list

# name the list elements using the levels of the grouping variable
list2env(list_protoconf_long_exp2_summary, envir = .GlobalEnv)



# v30 plot ----------------------------------------------------------------

df_summary_exp2_v30 <- as.data.frame(bind_rows(req.v30_conf, dec.v30_conf, pro.v30_conf,
                                               res.v30_conf, ask.v30_conf))
library(stringr)
df_summary_exp2_v30[c("intent", "question")] <- str_split_fixed(df_summary_exp2_v30$intent.q, "\\.", 2)

library(forcats)
df_summary_exp2_v30$intent <- fct_relevel(df_summary_exp2_v30$intent, "req", "dec", "pro", "res", "ask")

library(ggplot2)
my_palette <- c("req" = "#8fbdd3", "dec" = "#a2b38b",
                "pro" = "#dd811c", "res" = "#e9d5da", "ask" = "#9d5353")


# run this entire chunk
df_summary_exp2_v30$pattern_type <- ifelse(df_summary_exp2_v30$intent == "req", "circle", "stripe")
df_summary_exp2_v30$pattern_fill <- ifelse(df_summary_exp2_v30$intent == "req", "black", "white")
df_summary_exp2_v30$pattern_density <- ifelse(df_summary_exp2_v30$intent == "req", 0.5, 0.2)
df_summary_exp2_v30$pattern_alpha <- ifelse(df_summary_exp2_v30$intent == "req", 1, 0)

df_aux_v30 <- df_summary_exp2_v30
df_aux_v30$width <- 0.9
df_aux_v30$y_start <- 0

# Create the plot
plot_v30_exp2 <- ggplot() +
  geom_bar(data = df_summary_exp2_v30, 
           aes(x = intent, y = mean, fill = intent), 
           stat = "identity") +
  geom_tile_pattern(data = subset(df_aux_v30, intent == "req"), 
                    aes(x = intent, 
                        y = mean/2 + y_start, 
                        height = mean, 
                        width = width, 
                        fill = intent, 
                        pattern = pattern_type),
                    pattern_fill = "black", 
                    pattern_density = 0.01, 
                    pattern_alpha = 1, 
                    pattern_angle = 45) +
  geom_errorbar(data = df_summary_exp2_v30, 
                aes(x = intent, ymin = mean - se, ymax = mean + se), 
                width = 0.2) +
  ylim(0, 100) +
  labs(x = "", y = "") +
  scale_fill_manual(values = my_palette) +
  theme(axis.text = element_text(size=12),
        axis.title = element_text(size=14, face="bold", family = "sans"),
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = "none", 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(colour = "black"))





# v32 plot ----------------------------------------------------------------

df_summary_exp2_v32 <- as.data.frame(bind_rows(req.v32_conf, dec.v32_conf, pro.v32_conf,
                                               res.v32_conf, ask.v32_conf))
library(stringr)
df_summary_exp2_v32[c("intent", "question")] <- str_split_fixed(df_summary_exp2_v32$intent.q, "\\.", 2)

library(forcats)
df_summary_exp2_v32$intent <- fct_relevel(df_summary_exp2_v32$intent, "req", "dec", "pro", "res", "ask")

library(ggplot2)
my_palette <- c("req" = "#8fbdd3", "dec" = "#a2b38b",
                "pro" = "#dd811c", "res" = "#e9d5da", "ask" = "#9d5353")



df_summary_exp2_v32$pattern_type <- ifelse(df_summary_exp2_v32$intent == "dec", "circle", "stripe")
df_summary_exp2_v32$pattern_fill <- ifelse(df_summary_exp2_v32$intent == "dec", "black", "white")
df_summary_exp2_v32$pattern_density <- ifelse(df_summary_exp2_v32$intent == "dec", 0.5, 0.2)
df_summary_exp2_v32$pattern_alpha <- ifelse(df_summary_exp2_v32$intent == "dec", 1, 0)

df_aux_v32 <- df_summary_exp2_v32
df_aux_v32$width <- 0.9
df_aux_v32$y_start <- 0

# Create the plot
plot_v32_exp2 <- ggplot() +
  geom_bar(data = df_summary_exp2_v32, 
           aes(x = intent, y = mean, fill = intent), 
           stat = "identity") +
  geom_tile_pattern(data = subset(df_aux_v32, intent %in% c("dec")), 
                    aes(x = intent, 
                        y = mean/2 + y_start, 
                        height = mean, 
                        width = width, 
                        fill = intent, 
                        pattern = pattern_type),
                    pattern_fill = "black", 
                    pattern_density = 0.01, 
                    pattern_alpha = 1, 
                    pattern_angle = 45) +
  geom_errorbar(data = df_summary_exp2_v32, 
                aes(x = intent, ymin = mean - se, ymax = mean + se), 
                width = 0.2) +
  ylim(0, 100) +
  labs(x = "", y = "") +
  scale_fill_manual(values = my_palette) +
  theme(axis.text = element_text(size=12),
        axis.title = element_text(size=14, face="bold", family = "sans"),
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = "none", 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(colour = "black"))



# v37 plot ----------------------------------------------------------------

df_summary_exp2_v37 <- as.data.frame(bind_rows(req.v37_conf, dec.v37_conf, pro.v37_conf,
                                               res.v37_conf, ask.v37_conf))
library(stringr)
df_summary_exp2_v37[c("intent", "question")] <- str_split_fixed(df_summary_exp2_v37$intent.q, "\\.", 2)

library(forcats)
df_summary_exp2_v37$intent <- fct_relevel(df_summary_exp2_v37$intent, "req", "dec", "pro", "res", "ask")

library(ggplot2)
my_palette <- c("req" = "#8fbdd3", "dec" = "#a2b38b",
                "pro" = "#dd811c", "res" = "#e9d5da", "ask" = "#9d5353")


df_summary_exp2_v37$pattern_type <- ifelse(df_summary_exp2_v37$intent == "pro", "circle", "stripe")
df_summary_exp2_v37$pattern_fill <- ifelse(df_summary_exp2_v37$intent == "pro", "black", "white")
df_summary_exp2_v37$pattern_density <- ifelse(df_summary_exp2_v37$intent == "pro", 0.5, 0.2)
df_summary_exp2_v37$pattern_alpha <- ifelse(df_summary_exp2_v37$intent == "pro", 1, 0)

df_aux_v37 <- df_summary_exp2_v37
df_aux_v37$width <- 0.9
df_aux_v37$y_start <- 0

# Create the plot
plot_v37_exp2 <- ggplot() +
  geom_bar(data = df_summary_exp2_v37, 
           aes(x = intent, y = mean, fill = intent), 
           stat = "identity") +
  geom_tile_pattern(data = subset(df_aux_v37, intent == "pro"), 
                    aes(x = intent, 
                        y = mean/2 + y_start, 
                        height = mean, 
                        width = width, 
                        fill = intent, 
                        pattern = pattern_type),
                    pattern_fill = "black", 
                    pattern_density = 0.01, 
                    pattern_alpha = 1, 
                    pattern_angle = 45) +
  geom_errorbar(data = df_summary_exp2_v37, 
                aes(x = intent, ymin = mean - se, ymax = mean + se), 
                width = 0.2) +
  ylim(0, 100) +
  labs(x = "", y = "") +
  scale_fill_manual(values = my_palette) +
  theme(axis.text = element_text(size=12),
        axis.title = element_text(size=14, face="bold", family = "sans"),
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = "none", 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(colour = "black"))



# v7 plot ----------------------------------------------------------------

df_summary_exp2_v7 <- as.data.frame(bind_rows(req.v7_conf, dec.v7_conf, pro.v7_conf,
                                              res.v7_conf, ask.v7_conf))
library(stringr)
df_summary_exp2_v7[c("intent", "question")] <- str_split_fixed(df_summary_exp2_v7$intent.q, "\\.", 2)

library(forcats)
df_summary_exp2_v7$intent <- fct_relevel(df_summary_exp2_v7$intent, "req", "dec", "pro", "res", "ask")

library(ggplot2)
my_palette <- c("req" = "#8fbdd3", "dec" = "#a2b38b",
                "pro" = "#dd811c", "res" = "#e9d5da", "ask" = "#9d5353")


df_summary_exp2_v7$pattern_type <- ifelse(df_summary_exp2_v7$intent == "res", "circle", "stripe")
df_summary_exp2_v7$pattern_fill <- ifelse(df_summary_exp2_v7$intent == "res", "black", "white")
df_summary_exp2_v7$pattern_density <- ifelse(df_summary_exp2_v7$intent == "res", 0.5, 0.2)
df_summary_exp2_v7$pattern_alpha <- ifelse(df_summary_exp2_v7$intent == "res", 1, 0)

df_aux_v7 <- df_summary_exp2_v7
df_aux_v7$width <- 0.9
df_aux_v7$y_start <- 0

# Create the plot
plot_v7_exp2 <- ggplot() +
  geom_bar(data = df_summary_exp2_v7, 
           aes(x = intent, y = mean, fill = intent), 
           stat = "identity") +
  geom_tile_pattern(data = subset(df_aux_v7, intent == "res"), 
                    aes(x = intent, 
                        y = mean/2 + y_start, 
                        height = mean, 
                        width = width, 
                        fill = intent, 
                        pattern = pattern_type),
                    pattern_fill = "black", 
                    pattern_density = 0.01, 
                    pattern_alpha = 1, 
                    pattern_angle = 45) +
  geom_errorbar(data = df_summary_exp2_v7, 
                aes(x = intent, ymin = mean - se, ymax = mean + se), 
                width = 0.2) +
  ylim(0, 100) +
  labs(x = "", y = "") +
  scale_fill_manual(values = my_palette) +
  theme(axis.text = element_text(size=12),
        axis.title = element_text(size=14, face="bold", family = "sans"),
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = "none", 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(colour = "black"))



# v12 plot ----------------------------------------------------------------

df_summary_exp2_v12 <- as.data.frame(bind_rows(req.v12_conf, dec.v12_conf, pro.v12_conf,
                                               res.v12_conf, ask.v12_conf))
library(stringr)
df_summary_exp2_v12[c("intent", "question")] <- str_split_fixed(df_summary_exp2_v12$intent.q, "\\.", 2)

library(forcats)
df_summary_exp2_v12$intent <- fct_relevel(df_summary_exp2_v12$intent, "req", "dec", "pro", "res", "ask")

library(ggplot2)

# install.packages("ggpattern")
library(ggpattern)
#install.packages("sf")
library(sf)
library(ggplot2)



my_palette <- c("req" = "#8fbdd3", "dec" = "#a2b38b",
                "pro" = "#dd811c", "res" = "#e9d5da", "ask" = "#9d5353")

df_summary_exp2_v12$pattern_type <- ifelse(df_summary_exp2_v12$intent == "ask", "circle", "stripe")
df_summary_exp2_v12$pattern_fill <- ifelse(df_summary_exp2_v12$intent == "ask", "black", "white")
df_summary_exp2_v12$pattern_density <- ifelse(df_summary_exp2_v12$intent == "ask", 0.5, 0.2)
df_summary_exp2_v12$pattern_alpha <- ifelse(df_summary_exp2_v12$intent == "ask", 1, 0)

df_aux_v12 <- df_summary_exp2_v12
df_aux_v12$width <- 0.9
df_aux_v12$y_start <- 0

# Create the plot
plot_v12_exp2 <- ggplot() +
  geom_bar(data = df_summary_exp2_v12, 
           aes(x = intent, y = mean, fill = intent), 
           stat = "identity") +
  geom_tile_pattern(data = subset(df_aux_v12, intent == "ask"), 
                    aes(x = intent, 
                        y = mean/2 + y_start, 
                        height = mean, 
                        width = width, 
                        fill = intent, 
                        pattern = pattern_type),
                    pattern_fill = "black", 
                    pattern_density = 0.01, 
                    pattern_alpha = 1, 
                    pattern_angle = 45) +
  geom_errorbar(data = df_summary_exp2_v12, 
                aes(x = intent, ymin = mean - se, ymax = mean + se), 
                width = 0.2) +
  ylim(0, 100) +
  labs(x = "", y = "") +
  scale_fill_manual(values = my_palette) +
  theme(axis.text = element_text(size=12),
        axis.title = element_text(size=14, face="bold", family = "sans"),
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = "none", 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(colour = "black"))


# stacking ggplots --------------------------------------------------------

if (!require("cowplot")) {
  install.packages("cowplot")
}

library(cowplot)

# stack ggplots vertically
plot_grid(plot_v30_exp2, plot_v32_exp2, plot_v37_exp2, plot_v7_exp2, plot_v12_exp2, ncol = 1)


# Experiment 2, Table S5: Cochran's Q tests ---------------------------------------------

df_response_exp2_raw[is.na(df_response_exp2_raw)] <- 0

clips <- c("V30","V32","V37","V7","V12")  # order you want (optional)
categories <- c("label","object","activity","emotion","evaluation")

# helper to run Cochran's Q for one category
run_q <- function(cat) {
  cols <- paste0(clips, "_response_", cat)
  stopifnot(all(cols %in% names(df_response_exp2_raw)))
  
  m <- as.matrix(df_response_exp2_raw[, cols])
  m <- m[complete.cases(m), , drop = FALSE]  # keep only participants with all 5 responses
  
  q <- DescTools::CochranQTest(m)
  
  data.frame(
    category = cat,
    Q = unname(q$statistic),
    df_response_exp2_raw = unname(q$parameter),
    p = q$p.value,
    N = nrow(m)
  )
}

q_table <- bind_rows(lapply(categories, run_q))
q_table$Q <- round(q_table$Q, 2)
q_table$N <- NULL
# write.xlsx(q_table, file = "q_table.xlsx", overwrite = TRUE)


# Experiment 2, Table S6: McNemar's tests ---------------------------------

clips <- c("V30","V32","V37","V7","V12")  # keep this order consistent with your manuscript
categories <- c("label","object","activity","emotion","evaluation")

run_mcnemar_pairs <- function(cat, adjust_method = "holm") {
  cols <- paste0(clips, "_response_", cat)
  stopifnot(all(cols %in% names(df_response_exp2_raw)))
  
  # all pairwise clip comparisons
  pairs <- combn(clips, 2, simplify = FALSE)
  
  out <- map_dfr(pairs, function(p) {
    c1 <- paste0(p[1], "_response_", cat)
    c2 <- paste0(p[2], "_response_", cat)
    
    x <- df_response_exp2_raw[[c1]]
    y <- df_response_exp2_raw[[c2]]
    
    # coerce and drop missing pairwise
    x <- as.numeric(as.character(x))
    y <- as.numeric(as.character(y))
    cc <- complete.cases(x, y)
    x <- x[cc]; y <- y[cc]
    
    tab <- table(factor(x, levels = c(0,1)), factor(y, levels = c(0,1)))
    
    # McNemar test (use exact when discordant pairs are small)
    disc <- tab[1,2] + tab[2,1]
    exact_flag <- disc < 25
    
    mct <- stats::mcnemar.test(tab, correct = TRUE)
    if (exact_flag) {
      # exact version is in DescTools, if you prefer:
      # install.packages("DescTools")
      # library(DescTools)
      # mct <- DescTools::McNemarTest(tab, correct = TRUE, exact = TRUE)
      # If you don't want extra dependencies, keep asymptotic.
      mct <- stats::mcnemar.test(tab, correct = TRUE)
    }
    
    data.frame(
      category = cat,
      clip1 = p[1],
      clip2 = p[2],
      n00 = unname(tab[1,1]),
      n01 = unname(tab[1,2]),  # 0->1 (clip1=0, clip2=1)
      n10 = unname(tab[2,1]),  # 1->0 (clip1=1, clip2=0)
      n11 = unname(tab[2,2]),
      chi2 = unname(mct$statistic),
      df_response_exp2_raw = unname(mct$parameter),
      p = unname(mct$p.value),
      N_pair = length(x),
      stringsAsFactors = FALSE
    )
  })
  
  # multiplicity correction within each category (10 pairs per category)
  out$p_adj <- p.adjust(out$p, method = adjust_method)
  
  out
}

mcnemar_table <- bind_rows(lapply(categories, run_mcnemar_pairs, adjust_method = "holm"))

mcnemar_table <- mcnemar_table %>%
  mutate(
    chi2 = round(chi2, 2),
    p = signif(p, 3),
    p_adj = signif(p_adj, 3)
  ) %>%
  arrange(category, match(clip1, clips), match(clip2, clips))

mcnemar_table <- mcnemar_table %>%
  dplyr::rename(
    neither_clip = n00,
    clip2_only   = n01,
    clip1_only   = n10,
    both_clips   = n11
  )

mcnemar_table$df_response_exp2_raw <- NULL
mcnemar_table$p <- round(mcnemar_table$p, 3)
mcnemar_table$p_adj <- round(mcnemar_table$p_adj, 3)

mcnemar_table <- mcnemar_table %>%
  mutate(
    across(c(clip1, clip2), ~ case_when(
      str_detect(str_to_lower(as.character(.x)), "v7")  ~ "V-Elicited informative",
      str_detect(str_to_lower(as.character(.x)), "v12") ~ "V-Interrogative",
      str_detect(str_to_lower(as.character(.x)), "v30") ~ "V-Requestive",
      str_detect(str_to_lower(as.character(.x)), "v32") ~ "V-Expressive declarative",
      str_detect(str_to_lower(as.character(.x)), "v37") ~ "V-Spontaneous informative",
      TRUE ~ as.character(.x)
    ))
  )

library(dplyr)

clip_order <- c(
  "V-Requestive",
  "V-Expressive declarative",
  "V-Spontaneous informative",
  "V-Elicited informative",
  "V-Interrogative"
)

cat_order <- c("label", "object", "activity", "emotion", "evaluation")

mcnemar_table <- mcnemar_table %>%
  mutate(
    category = factor(category, levels = cat_order, ordered = TRUE),
    clip1    = factor(clip1, levels = clip_order, ordered = TRUE),
    clip2    = factor(clip2, levels = clip_order, ordered = TRUE)
  ) %>%
  arrange(category, clip1, clip2)

# write.xlsx(mcnemar_table, file = "mcnemar_table.xlsx", overwrite = TRUE)


# Experiment 2: coding irr ----------------------------------------------
# translation coding
kappa2(df_translation_irr[,c(1,2)], "unweighted")
dat_translation <- df_translation_irr[, c(1, 2)]
mean(dat_translation[[1]] == dat_translation[[2]], na.rm = TRUE) * 100

# response coding
kappa2(df_response_irr[,c(1,2)], "unweighted")
dat_response <- df_response_irr[, c(1, 2)]
mean(dat_response[[1]] == dat_response[[2]], na.rm = TRUE) * 100


# Experiment 3: USA demographics and descriptive stats --------------------------------------------------------------------

names(df_gis_ger_usa_raw) <- as.character(df_gis_ger_usa_raw[1, ])
df_gis_ger_usa_raw <- df_gis_ger_usa_raw[-1, ]
df_gis_ger_usa_raw$`NA` <- NULL
df_gis_ger_usa_raw[] <- lapply(df_gis_ger_usa_raw, function(x) type.convert(as.character(x), as.is = TRUE))

df_gis_usa_raw <- df_gis_ger_usa_raw[df_gis_ger_usa_raw$usa == 1, ]
df_gis_ger_raw <- df_gis_ger_usa_raw[df_gis_ger_usa_raw$usa == 0, ]

dim(df_gis_usa_raw)
dim(df_gis_ger_raw)

# how many intents were assigned to each V? 
# focusing on the five prototypical ones:

# how many intents did USA participants assign? 

mean((df_gis_usa_raw$v7_totalintent + df_gis_usa_raw$v12_totalintent + df_gis_usa_raw$v30_totalintent +
        df_gis_usa_raw$v32_totalintent + df_gis_usa_raw$v37_totalintent)/5)
sd((df_gis_usa_raw$v7_totalintent + df_gis_usa_raw$v12_totalintent + df_gis_usa_raw$v30_totalintent +
      df_gis_usa_raw$v32_totalintent + df_gis_usa_raw$v37_totalintent)/5)


# calculating usa and ger participants who assigned more than 1 intents 
# usa double choices with dec and others: dec != 0 and total (without dec) != 0

df_gis_usa_raw$v30_choice_totalwithoutdec <- df_gis_usa_raw$v30_choice_req + 
  df_gis_usa_raw$v30_choice_pro + df_gis_usa_raw$v30_choice_res + df_gis_usa_raw$v30_choice_ask
df_gis_usa_raw$v32_choice_totalwithoutdec <- df_gis_usa_raw$v32_choice_req + 
  df_gis_usa_raw$v32_choice_pro + df_gis_usa_raw$v32_choice_res + df_gis_usa_raw$v32_choice_ask
df_gis_usa_raw$v37_choice_totalwithoutdec <- df_gis_usa_raw$v37_choice_req + 
  df_gis_usa_raw$v37_choice_pro + df_gis_usa_raw$v37_choice_res + df_gis_usa_raw$v37_choice_ask
df_gis_usa_raw$v7_choice_totalwithoutdec <- df_gis_usa_raw$v7_choice_req + 
  df_gis_usa_raw$v7_choice_pro + df_gis_usa_raw$v7_choice_res + df_gis_usa_raw$v7_choice_ask
df_gis_usa_raw$v12_choice_totalwithoutdec <- df_gis_usa_raw$v12_choice_req + 
  df_gis_usa_raw$v12_choice_pro + df_gis_usa_raw$v12_choice_res + df_gis_usa_raw$v12_choice_ask

# subset the dataset to include subjects where dec != 0 and total (without dec) != 0
df_usa_total_v30double <- df_gis_usa_raw[df_gis_usa_raw$v30_choice_dec != 0 & df_gis_usa_raw$v30_choice_totalwithoutdec != 0, ]
df_usa_total_v32double <- df_gis_usa_raw[df_gis_usa_raw$v32_choice_dec != 0 & df_gis_usa_raw$v32_choice_totalwithoutdec != 0, ]
df_usa_total_v37double <- df_gis_usa_raw[df_gis_usa_raw$v37_choice_dec != 0 & df_gis_usa_raw$v37_choice_totalwithoutdec != 0, ]
df_usa_total_v7double <- df_gis_usa_raw[df_gis_usa_raw$v7_choice_dec != 0 & df_gis_usa_raw$v7_choice_totalwithoutdec != 0, ]
df_usa_total_v12double <- df_gis_usa_raw[df_gis_usa_raw$v12_choice_dec != 0 & df_gis_usa_raw$v12_choice_totalwithoutdec != 0, ]

# then calculating double selection with dec included 

table(df_gis_usa_raw$v30_totalintent)
(53-15)/53
dim(df_usa_total_v30double)[1]/(53-15)

table(df_gis_usa_raw$v32_totalintent)
(53-28)/53
dim(df_usa_total_v32double)[1]/(53-28)

table(df_gis_usa_raw$v37_totalintent)
(53-17)/53
dim(df_usa_total_v37double)[1]/(53-17)

table(df_gis_usa_raw$v7_totalintent)
(53-29)/53
dim(df_usa_total_v7double)[1]/(53-29)

table(df_gis_usa_raw$v12_totalintent)
(53-25)/53
dim(df_usa_total_v12double)[1]/(53-25)



# ger double selected

# PATCH 3: build the GER totalwithoutdec columns and df_ger_total_v*double frames
# (these were referenced below but never defined, so the German double-selection
# proportions were silently failing.)
df_gis_ger_raw$v30_choice_totalwithoutdec <- df_gis_ger_raw$v30_choice_req +
  df_gis_ger_raw$v30_choice_pro + df_gis_ger_raw$v30_choice_res + df_gis_ger_raw$v30_choice_ask
df_gis_ger_raw$v32_choice_totalwithoutdec <- df_gis_ger_raw$v32_choice_req +
  df_gis_ger_raw$v32_choice_pro + df_gis_ger_raw$v32_choice_res + df_gis_ger_raw$v32_choice_ask
df_gis_ger_raw$v37_choice_totalwithoutdec <- df_gis_ger_raw$v37_choice_req +
  df_gis_ger_raw$v37_choice_pro + df_gis_ger_raw$v37_choice_res + df_gis_ger_raw$v37_choice_ask
df_gis_ger_raw$v7_choice_totalwithoutdec  <- df_gis_ger_raw$v7_choice_req  +
  df_gis_ger_raw$v7_choice_pro  + df_gis_ger_raw$v7_choice_res  + df_gis_ger_raw$v7_choice_ask
df_gis_ger_raw$v12_choice_totalwithoutdec <- df_gis_ger_raw$v12_choice_req +
  df_gis_ger_raw$v12_choice_pro + df_gis_ger_raw$v12_choice_res + df_gis_ger_raw$v12_choice_ask

df_ger_total_v30double <- df_gis_ger_raw[df_gis_ger_raw$v30_choice_dec != 0 & df_gis_ger_raw$v30_choice_totalwithoutdec != 0, ]
df_ger_total_v32double <- df_gis_ger_raw[df_gis_ger_raw$v32_choice_dec != 0 & df_gis_ger_raw$v32_choice_totalwithoutdec != 0, ]
df_ger_total_v37double <- df_gis_ger_raw[df_gis_ger_raw$v37_choice_dec != 0 & df_gis_ger_raw$v37_choice_totalwithoutdec != 0, ]
df_ger_total_v7double  <- df_gis_ger_raw[df_gis_ger_raw$v7_choice_dec  != 0 & df_gis_ger_raw$v7_choice_totalwithoutdec  != 0, ]
df_ger_total_v12double <- df_gis_ger_raw[df_gis_ger_raw$v12_choice_dec != 0 & df_gis_ger_raw$v12_choice_totalwithoutdec != 0, ]

table(df_gis_ger_raw$v30_totalintent)
(37-12)/37
dim(df_ger_total_v30double)[1]/(37-12)

table(df_gis_ger_raw$v32_totalintent)
(37-25)/37
dim(df_ger_total_v32double)[1]/(37-25)

table(df_gis_ger_raw$v37_totalintent)
(37-5)/37
dim(df_ger_total_v37double)[1]/(37-5)

table(df_gis_ger_raw$v7_totalintent)
(37-28)/37
dim(df_ger_total_v7double)[1]/(37-28)

table(df_gis_ger_raw$v12_totalintent)
(37-16)/37
dim(df_ger_total_v12double)[1]/(37-16)

df_gis_usa_raw$v7_conf_dec <- pmax(df_gis_usa_raw$v7_conf_exp, df_gis_usa_raw$v7_conf_att)
df_gis_usa_raw$v12_conf_dec <- pmax(df_gis_usa_raw$v12_conf_exp, df_gis_usa_raw$v12_conf_att)
df_gis_usa_raw$v30_conf_dec <- pmax(df_gis_usa_raw$v30_conf_exp, df_gis_usa_raw$v30_conf_att)
df_gis_usa_raw$v32_conf_dec <- pmax(df_gis_usa_raw$v32_conf_exp, df_gis_usa_raw$v32_conf_att)
df_gis_usa_raw$v37_conf_dec <- pmax(df_gis_usa_raw$v37_conf_exp, df_gis_usa_raw$v37_conf_att)



# Experiment 3: GERMAN demographics and descriptive stats---------------------------------------------------------------------

summary(df_gis_usa_raw$child_age)
t.test(df_gis_ger_usa_raw$child_age ~ df_gis_ger_usa_raw$usa)

df_gis_ger_usa_raw$proto_totalintent <- df_gis_ger_usa_raw$v30_totalintent + 
  df_gis_ger_usa_raw$v32_totalintent + df_gis_ger_usa_raw$v37_totalintent +
  df_gis_ger_usa_raw$v7_totalintent + df_gis_ger_usa_raw$v12_totalintent
t.test(df_gis_ger_usa_raw$proto_totalintent/5 ~ df_gis_ger_usa_raw$usa)

df_gis_ger_raw$v7_conf_dec <- pmax(df_gis_ger_raw$v7_conf_exp, df_gis_ger_raw$v7_conf_att)
df_gis_ger_raw$v12_conf_dec <- pmax(df_gis_ger_raw$v12_conf_exp, df_gis_ger_raw$v12_conf_att)
df_gis_ger_raw$v30_conf_dec <- pmax(df_gis_ger_raw$v30_conf_exp, df_gis_ger_raw$v30_conf_att)
df_gis_ger_raw$v32_conf_dec <- pmax(df_gis_ger_raw$v32_conf_exp, df_gis_ger_raw$v32_conf_att)
df_gis_ger_raw$v37_conf_dec <- pmax(df_gis_ger_raw$v37_conf_exp, df_gis_ger_raw$v37_conf_att)



# Experiment 3, Figure 2: USA & GER bar graphs ----------------------------------------------------------------
# create the "score" variable which has 5 groups - aka the five questions 

# joining ger and usa data 
# Merge dataframes without worrying about whether they share column names or not 


df_gis_ger_usa_raw <- full_join(df_gis_usa_raw, df_gis_ger_raw)
table(df_gis_ger_usa_raw$usa)


# take the variables of interest
df_gis_ger_usa_protoconf <- dplyr::select(df_gis_ger_usa_raw, c("id",  # PATCH 2b: dplyr:: to avoid MASS::select clash
                                                         "v30_conf_req", "v30_conf_dec", 
                                                         "v30_conf_pro", "v30_conf_res", "v30_conf_ask",
                                                         "v32_conf_req", "v32_conf_dec", 
                                                         "v32_conf_pro", "v32_conf_res", "v32_conf_ask",
                                                         "v37_conf_req", "v37_conf_dec", 
                                                         "v37_conf_pro", "v37_conf_res", "v37_conf_ask",
                                                         "v7_conf_req", "v7_conf_dec", 
                                                         "v7_conf_pro", "v7_conf_res", "v7_conf_ask",
                                                         "v12_conf_req", "v12_conf_dec", 
                                                         "v12_conf_pro", "v12_conf_res", "v12_conf_ask"))


df_protoconf_long <- df_gis_ger_usa_protoconf %>%
  pivot_longer(cols = -id, 
               names_to = c("var", "group"),
               names_pattern = "(v[0-9]+_conf)_(.*)")
colnames(df_protoconf_long) <- c("id", "v_conf", "intent", "conf")
df_protoconf_long$conf[is.na(df_protoconf_long$conf)] <- 0

df_protoconf_long$intent <- as.factor(df_protoconf_long$intent)
df_protoconf_long$conf <- as.numeric(df_protoconf_long$conf)
# to preserve the id numbers, need to convert to character first 
df_protoconf_long$id <- as.character(df_protoconf_long$id)
df_protoconf_long_usa <- df_protoconf_long[df_protoconf_long$id < 300, ]
df_protoconf_long_ger <- df_protoconf_long[df_protoconf_long$id > 300, ]


# USA plotting using 5 bars ------------------------------------------------------------

## calculating summary stats for each intent 
# split the data frame by 'grouping_var' 
list_protoconf_long_usa <- split(df_protoconf_long_usa, interaction(df_protoconf_long_usa$intent, df_protoconf_long_usa$v_conf))

# create a summary function
summary_func <- function(df) {
  df %>%
    summarise(mean = mean(conf),
              se = sd(conf)/sqrt(n()),
              .groups = "drop")
}

# apply the summary function to each data frame in the list
list_protoconf_long_usa_summary <- lapply(list_protoconf_long_usa, summary_func)

# create a column in each list documenting the data frame name 

names_list <- names(list_protoconf_long_usa_summary)

list_protoconf_long_usa_summary <- lapply(names_list, function(name) {
  df <- list_protoconf_long_usa_summary[[name]]
  df$intent.q <- name
  return(df)
})

# Preserve the names of the list
names(list_protoconf_long_usa_summary) <- names_list

# name the list elements using the levels of the grouping variable
list2env(list_protoconf_long_usa_summary, envir = .GlobalEnv)



# v30 plot ----------------------------------------------------------------

df_summary_usa_v30 <- as.data.frame(bind_rows(req.v30_conf, dec.v30_conf,
                                              pro.v30_conf,
                                              res.v30_conf, ask.v30_conf))

df_summary_usa_v30[c("intent", "question")] <- str_split_fixed(df_summary_usa_v30$intent.q, "\\.", 2)
df_summary_usa_v30$intent <- fct_relevel(df_summary_usa_v30$intent, "req", "dec", "pro", "res", "ask")
my_palette <- c("req" = "#8fbdd3", "dec" = "#a2b38b",
                "pro" = "#dd811c", "res" = "#e9d5da", "ask" = "#9d5353")


# run this entire chunk

df_summary_usa_v30$pattern_type <- ifelse(df_summary_usa_v30$intent == "req", "circle", "stripe")
df_summary_usa_v30$pattern_fill <- ifelse(df_summary_usa_v30$intent == "req", "black", "white")
df_summary_usa_v30$pattern_density <- ifelse(df_summary_usa_v30$intent == "req", 0.5, 0.2)
df_summary_usa_v30$pattern_alpha <- ifelse(df_summary_usa_v30$intent == "req", 1, 0)

df_aux_v30 <- df_summary_usa_v30
df_aux_v30$width <- 0.9
df_aux_v30$y_start <- 0

# Create the plot
plot_v30_usa <- ggplot() +
  geom_bar(data = df_summary_usa_v30, 
           aes(x = intent, y = mean, fill = intent), 
           stat = "identity") +
  geom_tile_pattern(data = subset(df_aux_v30, intent == "req"), 
                    aes(x = intent, 
                        y = mean/2 + y_start, 
                        height = mean, 
                        width = width, 
                        fill = intent, 
                        pattern = pattern_type),
                    pattern_fill = "black", 
                    pattern_density = 0.01, 
                    pattern_alpha = 1, 
                    pattern_angle = 45) +
  geom_errorbar(data = df_summary_usa_v30, 
                aes(x = intent, ymin = mean - se, ymax = mean + se), 
                width = 0.2) +
  ylim(0, 100) +
  labs(x = "", y = "") +
  scale_fill_manual(values = my_palette) +
  theme(axis.text = element_text(size=12),
        axis.title = element_text(size=14, face="bold", family = "sans"),
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = "none", 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(colour = "black"))





# v32 plot ----------------------------------------------------------------

df_summary_usa_v32 <- as.data.frame(bind_rows(req.v32_conf, dec.v32_conf, pro.v32_conf,
                                              res.v32_conf, ask.v32_conf))
library(stringr)
df_summary_usa_v32[c("intent", "question")] <- str_split_fixed(df_summary_usa_v32$intent.q, "\\.", 2)

library(forcats)
df_summary_usa_v32$intent <- fct_relevel(df_summary_usa_v32$intent, "req", "dec", "pro", "res", "ask")

library(ggplot2)
my_palette <- c("req" = "#8fbdd3", "dec" = "#a2b38b",
                "pro" = "#dd811c", "res" = "#e9d5da", "ask" = "#9d5353")

# # no grid
# ggplot(df_summary_usa_v32, aes(x = intent, y = mean, fill = intent)) +
#   geom_bar(stat = "identity", color = "black") +
#   geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2) +
#   ylim(0, 100) +
#   labs(x = "", y = "") +
#   scale_fill_manual(values = my_palette) +
#   theme(axis.text = element_text(size=12),
#         axis.title = element_text(size=14, face="bold", family = "sans"),
#         panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
#         panel.background = element_blank(),
#         axis.line = element_line(colour = "black"))
# 


df_summary_usa_v32$pattern_type <- ifelse(df_summary_usa_v32$intent == "dec", "circle", "stripe")
df_summary_usa_v32$pattern_fill <- ifelse(df_summary_usa_v32$intent == "dec", "black", "white")
df_summary_usa_v32$pattern_density <- ifelse(df_summary_usa_v32$intent == "dec", 0.5, 0.2)
df_summary_usa_v32$pattern_alpha <- ifelse(df_summary_usa_v32$intent == "dec", 1, 0)

df_aux_v32 <- df_summary_usa_v32
df_aux_v32$width <- 0.9
df_aux_v32$y_start <- 0

# Create the plot
plot_v32_usa <- ggplot() +
  geom_bar(data = df_summary_usa_v32, 
           aes(x = intent, y = mean, fill = intent), 
           stat = "identity") +
  geom_tile_pattern(data = subset(df_aux_v32, intent %in% c("dec")), 
                    aes(x = intent, 
                        y = mean/2 + y_start, 
                        height = mean, 
                        width = width, 
                        fill = intent, 
                        pattern = pattern_type),
                    pattern_fill = "black", 
                    pattern_density = 0.01, 
                    pattern_alpha = 1, 
                    pattern_angle = 45) +
  geom_errorbar(data = df_summary_usa_v32, 
                aes(x = intent, ymin = mean - se, ymax = mean + se), 
                width = 0.2) +
  ylim(0, 100) +
  labs(x = "", y = "") +
  scale_fill_manual(values = my_palette) +
  theme(axis.text = element_text(size=12),
        axis.title = element_text(size=14, face="bold", family = "sans"),
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = "none", 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(colour = "black"))



# v37 plot ----------------------------------------------------------------

df_summary_usa_v37 <- as.data.frame(bind_rows(req.v37_conf, dec.v37_conf, pro.v37_conf,
                                              res.v37_conf, ask.v37_conf))
library(stringr)
df_summary_usa_v37[c("intent", "question")] <- str_split_fixed(df_summary_usa_v37$intent.q, "\\.", 2)

library(forcats)
df_summary_usa_v37$intent <- fct_relevel(df_summary_usa_v37$intent, "req", "dec", "pro", "res", "ask")

library(ggplot2)
my_palette <- c("req" = "#8fbdd3", "dec" = "#a2b38b",
                "pro" = "#dd811c", "res" = "#e9d5da", "ask" = "#9d5353")

# # no grid
# ggplot(df_summary_usa_v37, aes(x = intent, y = mean, fill = intent)) +
#   geom_bar(stat = "identity", color = "black") +
#   geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2) +
#   ylim(0, 100) +
#   labs(x = "", y = "") +
#   scale_fill_manual(values = my_palette) +
#   theme(axis.text = element_text(size=12),
#         axis.title = element_text(size=14, face="bold", family = "sans"),
#         panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
#         panel.background = element_blank(),
#         axis.line = element_line(colour = "black"))


df_summary_usa_v37$pattern_type <- ifelse(df_summary_usa_v37$intent == "pro", "circle", "stripe")
df_summary_usa_v37$pattern_fill <- ifelse(df_summary_usa_v37$intent == "pro", "black", "white")
df_summary_usa_v37$pattern_density <- ifelse(df_summary_usa_v37$intent == "pro", 0.5, 0.2)
df_summary_usa_v37$pattern_alpha <- ifelse(df_summary_usa_v37$intent == "pro", 1, 0)

df_aux_v37 <- df_summary_usa_v37
df_aux_v37$width <- 0.9
df_aux_v37$y_start <- 0

# Create the plot
plot_v37_usa <- ggplot() +
  geom_bar(data = df_summary_usa_v37, 
           aes(x = intent, y = mean, fill = intent), 
           stat = "identity") +
  geom_tile_pattern(data = subset(df_aux_v37, intent == "pro"), 
                    aes(x = intent, 
                        y = mean/2 + y_start, 
                        height = mean, 
                        width = width, 
                        fill = intent, 
                        pattern = pattern_type),
                    pattern_fill = "black", 
                    pattern_density = 0.01, 
                    pattern_alpha = 1, 
                    pattern_angle = 45) +
  geom_errorbar(data = df_summary_usa_v37, 
                aes(x = intent, ymin = mean - se, ymax = mean + se), 
                width = 0.2) +
  ylim(0, 100) +
  labs(x = "", y = "") +
  scale_fill_manual(values = my_palette) +
  theme(axis.text = element_text(size=12),
        axis.title = element_text(size=14, face="bold", family = "sans"),
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = "none", 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(colour = "black"))



# v7 plot ----------------------------------------------------------------

df_summary_usa_v7 <- as.data.frame(bind_rows(req.v7_conf, dec.v7_conf, pro.v7_conf,
                                             res.v7_conf, ask.v7_conf))
library(stringr)
df_summary_usa_v7[c("intent", "question")] <- str_split_fixed(df_summary_usa_v7$intent.q, "\\.", 2)

library(forcats)
df_summary_usa_v7$intent <- fct_relevel(df_summary_usa_v7$intent, "req", "dec", "pro", "res", "ask")

library(ggplot2)
my_palette <- c("req" = "#8fbdd3", "dec" = "#a2b38b",
                "pro" = "#dd811c", "res" = "#e9d5da", "ask" = "#9d5353")

# # without grid
# ggplot(df_summary_usa_v7, aes(x = intent, y = mean, fill = intent)) +
#   geom_bar(stat = "identity", color = "black") +
#   geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2) +
#   ylim(0, 100) +
#   labs(x = "", y = "") +
#   scale_fill_manual(values = my_palette) +
#   theme(axis.text = element_text(size=12),
#         axis.title = element_text(size=14, face="bold", family = "sans"),
#         panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
#         panel.background = element_blank(),
#         axis.line = element_line(colour = "black"))


df_summary_usa_v7$pattern_type <- ifelse(df_summary_usa_v7$intent == "res", "circle", "stripe")
df_summary_usa_v7$pattern_fill <- ifelse(df_summary_usa_v7$intent == "res", "black", "white")
df_summary_usa_v7$pattern_density <- ifelse(df_summary_usa_v7$intent == "res", 0.5, 0.2)
df_summary_usa_v7$pattern_alpha <- ifelse(df_summary_usa_v7$intent == "res", 1, 0)

df_aux_v7 <- df_summary_usa_v7
df_aux_v7$width <- 0.9
df_aux_v7$y_start <- 0

# Create the plot
plot_v7_usa <- ggplot() +
  geom_bar(data = df_summary_usa_v7, 
           aes(x = intent, y = mean, fill = intent), 
           stat = "identity") +
  geom_tile_pattern(data = subset(df_aux_v7, intent == "res"), 
                    aes(x = intent, 
                        y = mean/2 + y_start, 
                        height = mean, 
                        width = width, 
                        fill = intent, 
                        pattern = pattern_type),
                    pattern_fill = "black", 
                    pattern_density = 0.01, 
                    pattern_alpha = 1, 
                    pattern_angle = 45) +
  geom_errorbar(data = df_summary_usa_v7, 
                aes(x = intent, ymin = mean - se, ymax = mean + se), 
                width = 0.2) +
  ylim(0, 100) +
  labs(x = "", y = "") +
  scale_fill_manual(values = my_palette) +
  theme(axis.text = element_text(size=12),
        axis.title = element_text(size=14, face="bold", family = "sans"),
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = "none", 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(colour = "black"))



# v12 plot ----------------------------------------------------------------

df_summary_usa_v12 <- as.data.frame(bind_rows(req.v12_conf, dec.v12_conf, pro.v12_conf,
                                              res.v12_conf, ask.v12_conf))

df_summary_usa_v12[c("intent", "question")] <- str_split_fixed(df_summary_usa_v12$intent.q, "\\.", 2)

# Add a new column indicating which groups need pattern

df_summary_usa_v12$intent <- fct_relevel(df_summary_usa_v12$intent, "req", "dec", "pro", "res", "ask")


# ggplot(df_summary_usa_v12, aes(x = intent, y = mean, fill = intent)) +
#   geom_bar_pattern(aes(pattern = pattern_type,
#                        pattern_fill = pattern_fill,
#                        pattern_density = pattern_density,
#                        pattern_alpha = pattern_alpha),
#                    stat = "identity", color = "black", pattern_angle = 45) +
#   geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2) +
#   ylim(0, 100) +
#   labs(x = "", y = "") +
#   scale_fill_manual(values = my_palette) +
#   theme(axis.text = element_text(size=12),
#         axis.title = element_text(size=14, face="bold", family = "sans"),
#         panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
#         panel.background = element_blank(),
#         axis.line = element_line(colour = "black"))



my_palette <- c("req" = "#8fbdd3", "dec" = "#a2b38b",
                "pro" = "#dd811c", "res" = "#e9d5da", "ask" = "#9d5353")

df_summary_usa_v12$pattern_type <- ifelse(df_summary_usa_v12$intent == "ask", "circle", "stripe")
df_summary_usa_v12$pattern_fill <- ifelse(df_summary_usa_v12$intent == "ask", "black", "white")
df_summary_usa_v12$pattern_density <- ifelse(df_summary_usa_v12$intent == "ask", 0.5, 0.2)
df_summary_usa_v12$pattern_alpha <- ifelse(df_summary_usa_v12$intent == "ask", 1, 0)

df_aux_v12 <- df_summary_usa_v12
df_aux_v12$width <- 0.9
df_aux_v12$y_start <- 0

# Create the plot
plot_v12_usa <- ggplot() +
  geom_bar(data = df_summary_usa_v12, 
           aes(x = intent, y = mean, fill = intent), 
           stat = "identity") +
  geom_tile_pattern(data = subset(df_aux_v12, intent == "ask"), 
                    aes(x = intent, 
                        y = mean/2 + y_start, 
                        height = mean, 
                        width = width, 
                        fill = intent, 
                        pattern = pattern_type),
                    pattern_fill = "black", 
                    pattern_density = 0.01, 
                    pattern_alpha = 1, 
                    pattern_angle = 45) +
  geom_errorbar(data = df_summary_usa_v12, 
                aes(x = intent, ymin = mean - se, ymax = mean + se), 
                width = 0.2) +
  ylim(0, 100) +
  labs(x = "", y = "") +
  scale_fill_manual(values = my_palette) +
  theme(axis.text = element_text(size=12),
        axis.title = element_text(size=14, face="bold", family = "sans"),
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = "none", 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(colour = "black"))


# stacking ggplots --------------------------------------------------------

plot_grid(plot_v30_usa, plot_v32_usa, plot_v37_usa, plot_v7_usa, plot_v12_usa, ncol = 1)

# GERMAN plotting using 5 bars ------------------------------------------------------------

## calculating summary stats for each intent 
# split the data frame by 'grouping_var' 
list_protoconf_long_ger <- split(df_protoconf_long_ger, interaction(df_protoconf_long_ger$intent, df_protoconf_long_ger$v_conf))
# View(list_protoconf_long_ger)
# create a summary function
summary_func <- function(df) {
  df %>%
    summarise(mean = mean(conf),
              se = sd(conf)/sqrt(n()),
              .groups = "drop")
}

# apply the summary function to each data frame in the list
list_protoconf_long_ger_summary <- lapply(list_protoconf_long_ger, summary_func)

# create a column in each list documenting the data frame name 

names_list <- names(list_protoconf_long_ger_summary)

list_protoconf_long_ger_summary <- lapply(names_list, function(name) {
  df <- list_protoconf_long_ger_summary[[name]]
  df$intent.q <- name
  return(df)
})

# Preserve the names of the list
names(list_protoconf_long_ger_summary) <- names_list

# name the list elements using the levels of the grouping variable
list2env(list_protoconf_long_ger_summary, envir = .GlobalEnv)



# v30 plot ----------------------------------------------------------------

df_summary_ger_v30 <- as.data.frame(bind_rows(req.v30_conf, dec.v30_conf, pro.v30_conf,
                                              res.v30_conf, ask.v30_conf))
library(stringr)
df_summary_ger_v30[c("intent", "question")] <- str_split_fixed(df_summary_ger_v30$intent.q, "\\.", 2)

library(forcats)
df_summary_ger_v30$intent <- fct_relevel(df_summary_ger_v30$intent, "req", "dec", "pro", "res", "ask")

library(ggplot2)
my_palette <- c("req" = "#8fbdd3", "dec" = "#a2b38b",
                "pro" = "#dd811c", "res" = "#e9d5da", "ask" = "#9d5353")


# run this entire chunk
df_summary_ger_v30$pattern_type <- ifelse(df_summary_ger_v30$intent == "req", "circle", "stripe")
df_summary_ger_v30$pattern_fill <- ifelse(df_summary_ger_v30$intent == "req", "black", "white")
df_summary_ger_v30$pattern_density <- ifelse(df_summary_ger_v30$intent == "req", 0.5, 0.2)
df_summary_ger_v30$pattern_alpha <- ifelse(df_summary_ger_v30$intent == "req", 1, 0)

df_aux_v30 <- df_summary_ger_v30
df_aux_v30$width <- 0.9
df_aux_v30$y_start <- 0

# Create the plot
plot_v30_ger <- ggplot() +
  geom_bar(data = df_summary_ger_v30, 
           aes(x = intent, y = mean, fill = intent), 
           stat = "identity") +
  geom_tile_pattern(data = subset(df_aux_v30, intent == "req"), 
                    aes(x = intent, 
                        y = mean/2 + y_start, 
                        height = mean, 
                        width = width, 
                        fill = intent, 
                        pattern = pattern_type),
                    pattern_fill = "black", 
                    pattern_density = 0.01, 
                    pattern_alpha = 1, 
                    pattern_angle = 45) +
  geom_errorbar(data = df_summary_ger_v30, 
                aes(x = intent, ymin = mean - se, ymax = mean + se), 
                width = 0.2) +
  ylim(0, 100) +
  labs(x = "", y = "") +
  scale_fill_manual(values = my_palette) +
  theme(axis.text = element_text(size=12),
        axis.title = element_text(size=14, face="bold", family = "sans"),
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = "none", 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(colour = "black"))





# v32 plot ----------------------------------------------------------------

df_summary_ger_v32 <- as.data.frame(bind_rows(req.v32_conf, dec.v32_conf, pro.v32_conf,
                                              res.v32_conf, ask.v32_conf))
library(stringr)
df_summary_ger_v32[c("intent", "question")] <- str_split_fixed(df_summary_ger_v32$intent.q, "\\.", 2)

library(forcats)
df_summary_ger_v32$intent <- fct_relevel(df_summary_ger_v32$intent, "req", "dec", "pro", "res", "ask")

library(ggplot2)
my_palette <- c("req" = "#8fbdd3", "dec" = "#a2b38b",
                "pro" = "#dd811c", "res" = "#e9d5da", "ask" = "#9d5353")



df_summary_ger_v32$pattern_type <- ifelse(df_summary_ger_v32$intent == "dec", "circle", "stripe")
df_summary_ger_v32$pattern_fill <- ifelse(df_summary_ger_v32$intent == "dec", "black", "white")
df_summary_ger_v32$pattern_density <- ifelse(df_summary_ger_v32$intent == "dec", 0.5, 0.2)
df_summary_ger_v32$pattern_alpha <- ifelse(df_summary_ger_v32$intent == "dec", 1, 0)

df_aux_v32 <- df_summary_ger_v32
df_aux_v32$width <- 0.9
df_aux_v32$y_start <- 0

# Create the plot
plot_v32_ger <- ggplot() +
  geom_bar(data = df_summary_ger_v32, 
           aes(x = intent, y = mean, fill = intent), 
           stat = "identity") +
  geom_tile_pattern(data = subset(df_aux_v32, intent %in% c("dec")), 
                    aes(x = intent, 
                        y = mean/2 + y_start, 
                        height = mean, 
                        width = width, 
                        fill = intent, 
                        pattern = pattern_type),
                    pattern_fill = "black", 
                    pattern_density = 0.01, 
                    pattern_alpha = 1, 
                    pattern_angle = 45) +
  geom_errorbar(data = df_summary_ger_v32, 
                aes(x = intent, ymin = mean - se, ymax = mean + se), 
                width = 0.2) +
  ylim(0, 100) +
  labs(x = "", y = "") +
  scale_fill_manual(values = my_palette) +
  theme(axis.text = element_text(size=12),
        axis.title = element_text(size=14, face="bold", family = "sans"),
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = "none", 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(colour = "black"))



# v37 plot ----------------------------------------------------------------

df_summary_ger_v37 <- as.data.frame(bind_rows(req.v37_conf, dec.v37_conf, pro.v37_conf,
                                              res.v37_conf, ask.v37_conf))
library(stringr)
df_summary_ger_v37[c("intent", "question")] <- str_split_fixed(df_summary_ger_v37$intent.q, "\\.", 2)

library(forcats)
df_summary_ger_v37$intent <- fct_relevel(df_summary_ger_v37$intent, "req", "dec", "pro", "res", "ask")

library(ggplot2)
my_palette <- c("req" = "#8fbdd3", "dec" = "#a2b38b",
                "pro" = "#dd811c", "res" = "#e9d5da", "ask" = "#9d5353")


df_summary_ger_v37$pattern_type <- ifelse(df_summary_ger_v37$intent == "pro", "circle", "stripe")
df_summary_ger_v37$pattern_fill <- ifelse(df_summary_ger_v37$intent == "pro", "black", "white")
df_summary_ger_v37$pattern_density <- ifelse(df_summary_ger_v37$intent == "pro", 0.5, 0.2)
df_summary_ger_v37$pattern_alpha <- ifelse(df_summary_ger_v37$intent == "pro", 1, 0)

df_aux_v37 <- df_summary_ger_v37
df_aux_v37$width <- 0.9
df_aux_v37$y_start <- 0

# Create the plot
plot_v37_ger <- ggplot() +
  geom_bar(data = df_summary_ger_v37, 
           aes(x = intent, y = mean, fill = intent), 
           stat = "identity") +
  geom_tile_pattern(data = subset(df_aux_v37, intent == "pro"), 
                    aes(x = intent, 
                        y = mean/2 + y_start, 
                        height = mean, 
                        width = width, 
                        fill = intent, 
                        pattern = pattern_type),
                    pattern_fill = "black", 
                    pattern_density = 0.01, 
                    pattern_alpha = 1, 
                    pattern_angle = 45) +
  geom_errorbar(data = df_summary_ger_v37, 
                aes(x = intent, ymin = mean - se, ymax = mean + se), 
                width = 0.2) +
  ylim(0, 100) +
  labs(x = "", y = "") +
  scale_fill_manual(values = my_palette) +
  theme(axis.text = element_text(size=12),
        axis.title = element_text(size=14, face="bold", family = "sans"),
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = "none", 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(colour = "black"))



# v7 plot ----------------------------------------------------------------

df_summary_ger_v7 <- as.data.frame(bind_rows(req.v7_conf, dec.v7_conf, pro.v7_conf,
                                             res.v7_conf, ask.v7_conf))
library(stringr)
df_summary_ger_v7[c("intent", "question")] <- str_split_fixed(df_summary_ger_v7$intent.q, "\\.", 2)

library(forcats)
df_summary_ger_v7$intent <- fct_relevel(df_summary_ger_v7$intent, "req", "dec", "pro", "res", "ask")

library(ggplot2)
my_palette <- c("req" = "#8fbdd3", "dec" = "#a2b38b",
                "pro" = "#dd811c", "res" = "#e9d5da", "ask" = "#9d5353")


df_summary_ger_v7$pattern_type <- ifelse(df_summary_ger_v7$intent == "res", "circle", "stripe")
df_summary_ger_v7$pattern_fill <- ifelse(df_summary_ger_v7$intent == "res", "black", "white")
df_summary_ger_v7$pattern_density <- ifelse(df_summary_ger_v7$intent == "res", 0.5, 0.2)
df_summary_ger_v7$pattern_alpha <- ifelse(df_summary_ger_v7$intent == "res", 1, 0)

df_aux_v7 <- df_summary_ger_v7
df_aux_v7$width <- 0.9
df_aux_v7$y_start <- 0

# Create the plot
plot_v7_ger <- ggplot() +
  geom_bar(data = df_summary_ger_v7, 
           aes(x = intent, y = mean, fill = intent), 
           stat = "identity") +
  geom_tile_pattern(data = subset(df_aux_v7, intent == "res"), 
                    aes(x = intent, 
                        y = mean/2 + y_start, 
                        height = mean, 
                        width = width, 
                        fill = intent, 
                        pattern = pattern_type),
                    pattern_fill = "black", 
                    pattern_density = 0.01, 
                    pattern_alpha = 1, 
                    pattern_angle = 45) +
  geom_errorbar(data = df_summary_ger_v7, 
                aes(x = intent, ymin = mean - se, ymax = mean + se), 
                width = 0.2) +
  ylim(0, 100) +
  labs(x = "", y = "") +
  scale_fill_manual(values = my_palette) +
  theme(axis.text = element_text(size=12),
        axis.title = element_text(size=14, face="bold", family = "sans"),
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = "none", 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(colour = "black"))



# v12 plot ----------------------------------------------------------------

df_summary_ger_v12 <- as.data.frame(bind_rows(req.v12_conf, dec.v12_conf, pro.v12_conf,
                                              res.v12_conf, ask.v12_conf))
library(stringr)
df_summary_ger_v12[c("intent", "question")] <- str_split_fixed(df_summary_ger_v12$intent.q, "\\.", 2)

library(forcats)
df_summary_ger_v12$intent <- fct_relevel(df_summary_ger_v12$intent, "req", "dec", "pro", "res", "ask")

library(ggplot2)

# install.packages("ggpattern")
library(ggpattern)
#install.packages("sf")
library(sf)
library(ggplot2)



my_palette <- c("req" = "#8fbdd3", "dec" = "#a2b38b",
                "pro" = "#dd811c", "res" = "#e9d5da", "ask" = "#9d5353")

df_summary_ger_v12$pattern_type <- ifelse(df_summary_ger_v12$intent == "ask", "circle", "stripe")
df_summary_ger_v12$pattern_fill <- ifelse(df_summary_ger_v12$intent == "ask", "black", "white")
df_summary_ger_v12$pattern_density <- ifelse(df_summary_ger_v12$intent == "ask", 0.5, 0.2)
df_summary_ger_v12$pattern_alpha <- ifelse(df_summary_ger_v12$intent == "ask", 1, 0)

df_aux_v12 <- df_summary_ger_v12
df_aux_v12$width <- 0.9
df_aux_v12$y_start <- 0

# Create the plot
plot_v12_ger <- ggplot() +
  geom_bar(data = df_summary_ger_v12, 
           aes(x = intent, y = mean, fill = intent), 
           stat = "identity") +
  geom_tile_pattern(data = subset(df_aux_v12, intent == "ask"), 
                    aes(x = intent, 
                        y = mean/2 + y_start, 
                        height = mean, 
                        width = width, 
                        fill = intent, 
                        pattern = pattern_type),
                    pattern_fill = "black", 
                    pattern_density = 0.01, 
                    pattern_alpha = 1, 
                    pattern_angle = 45) +
  geom_errorbar(data = df_summary_ger_v12, 
                aes(x = intent, ymin = mean - se, ymax = mean + se), 
                width = 0.2) +
  ylim(0, 100) +
  labs(x = "", y = "") +
  scale_fill_manual(values = my_palette) +
  theme(axis.text = element_text(size=12),
        axis.title = element_text(size=14, face="bold", family = "sans"),
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = "none", 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(colour = "black"))


# stacking ggplots --------------------------------------------------------

if (!require("cowplot")) {
  install.packages("cowplot")
}

library(cowplot)

# stack ggplots vertically
plot_grid(plot_v30_ger, plot_v32_ger, plot_v37_ger, plot_v7_ger, plot_v12_ger, ncol = 1)


# Experiment 3: USA & GERMAN descriptive stats comparisons -------------------------------------------------------

dim(df_gis_ger_usa_raw)
dim(df_gis_ger_raw)
table(df_gis_ger_usa_raw$usa)
summary(df_gis_usa_raw$child_age)
t.test(df_gis_ger_usa_raw$child_age ~ df_gis_ger_usa_raw$usa)

# level of education - for documentation purpose 

# df_gis_usa_raw$parent_edu_years <- df_gis_usa_raw$parent_edu
# df_gis_usa_raw$parent_edu_years[df_gis_usa_raw$parent_edu_years == "Some college"] <- 14
# df_gis_usa_raw$parent_edu_years[df_gis_usa_raw$parent_edu_years == "College degree"] <- 16
# df_gis_usa_raw$parent_edu_years[df_gis_usa_raw$parent_edu_years == "Graduate school or professional degree"] <- 18
# df_gis_usa_raw$parent_edu_years <- as.numeric(df_gis_usa_raw$parent_edu_years)
# 
# df_gis_ger_raw$parent_edu_years <- df_gis_ger_raw$parent_edu
# df_gis_ger_raw$parent_edu_years[df_gis_ger_raw$parent_edu_years == "Realschulabschluss"] <- 10
# df_gis_ger_raw$parent_edu_years[df_gis_ger_raw$parent_edu_years == "Abitur/Fachabitur"] <- 12
# df_gis_ger_raw$parent_edu_years[df_gis_ger_raw$parent_edu_years == "Ausbildung"] <- 12
# df_gis_ger_raw$parent_edu_years[df_gis_ger_raw$parent_edu_years == "Bachelor"] <- 16
# df_gis_ger_raw$parent_edu_years[df_gis_ger_raw$parent_edu_years == "Master/Diplom/Magister"] <- 18
# df_gis_ger_raw$parent_edu_years[df_gis_ger_raw$parent_edu_years == "2. Juristisches Staatsexamen"] <- 19
# df_gis_ger_raw$parent_edu_years[df_gis_ger_raw$parent_edu_years == "2. Staatsexamen"] <- 19
# df_gis_ger_raw$parent_edu_years[df_gis_ger_raw$parent_edu_years == "Promotion"] <- 21
# df_gis_ger_raw$parent_edu_years <- as.numeric(df_gis_ger_raw$parent_edu_years)
# 
# 
# df_gis_ger_usa_raw$parent_edu_years <- df_gis_ger_usa_raw$parent_edu
# df_gis_ger_usa_raw$parent_edu_years[df_gis_ger_usa_raw$parent_edu_years == "Some college"] <- 14
# df_gis_ger_usa_raw$parent_edu_years[df_gis_ger_usa_raw$parent_edu_years == "College degree"] <- 16
# df_gis_ger_usa_raw$parent_edu_years[df_gis_ger_usa_raw$parent_edu_years == "Graduate school or professional degree"] <- 18
# 
# df_gis_ger_usa_raw$parent_edu_years[df_gis_ger_usa_raw$parent_edu_years == "Realschulabschluss"] <- 10
# df_gis_ger_usa_raw$parent_edu_years[df_gis_ger_usa_raw$parent_edu_years == "Abitur/Fachabitur"] <- 12
# df_gis_ger_usa_raw$parent_edu_years[df_gis_ger_usa_raw$parent_edu_years == "Ausbildung"] <- 12
# df_gis_ger_usa_raw$parent_edu_years[df_gis_ger_usa_raw$parent_edu_years == "Bachelor"] <- 16
# df_gis_ger_usa_raw$parent_edu_years[df_gis_ger_usa_raw$parent_edu_years == "Master/Diplom/Magister"] <- 18
# df_gis_ger_usa_raw$parent_edu_years[df_gis_ger_usa_raw$parent_edu_years == "2. Juristisches Staatsexamen"] <- 19
# df_gis_ger_usa_raw$parent_edu_years[df_gis_ger_usa_raw$parent_edu_years == "2. Staatsexamen"] <- 19
# df_gis_ger_usa_raw$parent_edu_years[df_gis_ger_usa_raw$parent_edu_years == "Promotion"] <- 21
# df_gis_ger_usa_raw$parent_edu_years <- as.numeric(df_gis_ger_usa_raw$parent_edu_years)

summary(df_gis_usa_raw$parent_edu_years)
sd(df_gis_usa_raw$parent_edu_years)

summary(df_gis_ger_raw$parent_edu_years)
sd(df_gis_ger_raw$parent_edu_years)


df_gis_ger_usa_raw$proto_totalintent <- df_gis_ger_usa_raw$v30_totalintent + 
  df_gis_ger_usa_raw$v32_totalintent + df_gis_ger_usa_raw$v37_totalintent +
  df_gis_ger_usa_raw$v7_totalintent + df_gis_ger_usa_raw$v12_totalintent
t.test(df_gis_ger_usa_raw$proto_totalintent/5 ~ df_gis_ger_usa_raw$usa)

summary(df_gis_usa_raw$parent_age)
sd(df_gis_usa_raw$parent_age)
summary(df_gis_ger_raw$parent_age)
sd(df_gis_ger_raw$parent_age)

table(df_gis_usa_raw$relationship)
table(df_gis_ger_raw$relationship)

36/37

t.test(df_gis_ger_usa_raw$child_age ~ df_gis_ger_usa_raw$usa)
t.test(df_gis_ger_usa_raw$parent_age ~ df_gis_ger_usa_raw$usa)
t.test(df_gis_ger_usa_raw$parent_edu_years ~ df_gis_ger_usa_raw$usa)

table(df_gis_usa_raw$relationship)
table(df_gis_ger_raw$relationship)

# overall average number of intents selected:
mean((df_gis_usa_raw$v7_totalintent + df_gis_usa_raw$v12_totalintent + df_gis_usa_raw$v30_totalintent +
        df_gis_usa_raw$v32_totalintent + df_gis_usa_raw$v37_totalintent)/5)
sd((df_gis_usa_raw$v7_totalintent + df_gis_usa_raw$v12_totalintent + df_gis_usa_raw$v30_totalintent +
      df_gis_usa_raw$v32_totalintent + df_gis_usa_raw$v37_totalintent)/5)
summary(df_gis_usa_raw$v7_totalintent)
summary(df_gis_usa_raw$v12_totalintent)
summary(df_gis_usa_raw$v30_totalintent)
summary(df_gis_usa_raw$v32_totalintent)
summary(df_gis_usa_raw$v37_totalintent)

mean((df_gis_ger_raw$v7_totalintent + df_gis_ger_raw$v12_totalintent + df_gis_ger_raw$v30_totalintent +
        df_gis_ger_raw$v32_totalintent + df_gis_ger_raw$v37_totalintent)/5)
sd((df_gis_ger_raw$v7_totalintent + df_gis_ger_raw$v12_totalintent + df_gis_ger_raw$v30_totalintent +
      df_gis_ger_raw$v32_totalintent + df_gis_ger_raw$v37_totalintent)/5)
summary(df_gis_ger_raw$v7_totalintent)
summary(df_gis_ger_raw$v12_totalintent)
summary(df_gis_ger_raw$v30_totalintent)
summary(df_gis_ger_raw$v32_totalintent)
summary(df_gis_ger_raw$v37_totalintent)

# overall average number of intents selected:
mean((df_gis_usa_raw$v7_totalintent + df_gis_usa_raw$v12_totalintent + df_gis_usa_raw$v30_totalintent +
        df_gis_usa_raw$v32_totalintent + df_gis_usa_raw$v37_totalintent)/5)
sd((df_gis_usa_raw$v7_totalintent + df_gis_usa_raw$v12_totalintent + df_gis_usa_raw$v30_totalintent +
      df_gis_usa_raw$v32_totalintent + df_gis_usa_raw$v37_totalintent)/5)
summary(df_gis_usa_raw$v7_totalintent)
summary(df_gis_usa_raw$v12_totalintent)
summary(df_gis_usa_raw$v30_totalintent)
summary(df_gis_usa_raw$v32_totalintent)
summary(df_gis_usa_raw$v37_totalintent)

mean((df_gis_ger_raw$v7_totalintent + df_gis_ger_raw$v12_totalintent + df_gis_ger_raw$v30_totalintent +
        df_gis_ger_raw$v32_totalintent + df_gis_ger_raw$v37_totalintent)/5)
sd((df_gis_ger_raw$v7_totalintent + df_gis_ger_raw$v12_totalintent + df_gis_ger_raw$v30_totalintent +
      df_gis_ger_raw$v32_totalintent + df_gis_ger_raw$v37_totalintent)/5)
summary(df_gis_ger_raw$v7_totalintent)
summary(df_gis_ger_raw$v12_totalintent)
summary(df_gis_ger_raw$v30_totalintent)
summary(df_gis_ger_raw$v32_totalintent)
summary(df_gis_ger_raw$v37_totalintent)

m1 <- lm(df_gis_ger_usa_raw$totalnumintent ~ df_gis_ger_usa_raw$usa + df_gis_ger_usa_raw$parent_age) 
summary(m1) #0.08~

# Experiment 3, Table S7: USA percentage scores ---------------------------------------

df_gis_usa_choice <- df_gis_usa_raw %>%
  dplyr::select(id, matches("^v(7|12|30|32|37)_choice_[A-Za-z]{3}$"))

intent_order <- c("req","dec","pro","res","ask")   # others will go last
video_order  <- c("v30","v32","v37","v7","v12")

pct_usa_by_video_intent <- df_gis_usa_choice %>%
  pivot_longer(-id, names_to = "col", values_to = "val") %>%
  mutate(
    video  = str_extract(col, "^v\\d+"),
    intent = str_extract(col, "(?<=_choice_)[A-Za-z]{3}$"),
    val_num = suppressWarnings(as.numeric(as.character(val)))
  ) %>%
  group_by(video, intent) %>%
  summarise(
    pct_usa_1 = 100 * mean(val_num == 1, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    video  = factor(video, levels = video_order, ordered = TRUE),
    intent = factor(intent, levels = c(intent_order, setdiff(sort(unique(intent)), intent_order)),
                    ordered = TRUE)
  ) %>%
  arrange(video, intent) %>%
  pivot_wider(names_from = intent, values_from = pct_usa_1)

pct_usa_by_video_intent <- pct_usa_by_video_intent %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

pct_usa_by_video_intent <- pct_usa_by_video_intent %>%
  mutate(across(where(is.numeric), ~ paste0(formatC(.x, format = "f", digits = 2), "%")))

# write.csv(pct_usa_by_video_intent, 
#           file = "filepath/pct_usa_by_video_intent.csv", row.names = TRUE )


summary(df_gis_usa_raw$v30_conf_req)
summary(df_gis_usa_raw$v30_conf_dec)
summary(df_gis_usa_raw$v30_conf_pro)
summary(df_gis_usa_raw$v30_conf_res)
summary(df_gis_usa_raw$v30_conf_ask)

summary(df_gis_usa_raw$v32_conf_req)
summary(df_gis_usa_raw$v32_conf_dec)
summary(df_gis_usa_raw$v32_conf_pro)
summary(df_gis_usa_raw$v32_conf_res)
summary(df_gis_usa_raw$v32_conf_ask)

summary(df_gis_usa_raw$v37_conf_req)
summary(df_gis_usa_raw$v37_conf_dec)
summary(df_gis_usa_raw$v37_conf_pro)
summary(df_gis_usa_raw$v37_conf_res)
summary(df_gis_usa_raw$v37_conf_ask)

summary(df_gis_usa_raw$v7_conf_req)
summary(df_gis_usa_raw$v7_conf_dec)
summary(df_gis_usa_raw$v7_conf_pro)
summary(df_gis_usa_raw$v7_conf_res)
summary(df_gis_usa_raw$v7_conf_ask)

summary(df_gis_usa_raw$v12_conf_req)
summary(df_gis_usa_raw$v12_conf_dec)
summary(df_gis_usa_raw$v12_conf_pro)
summary(df_gis_usa_raw$v12_conf_res)
summary(df_gis_usa_raw$v12_conf_ask)




summary(df_gis_ger_raw$v30_conf_req)
summary(df_gis_ger_raw$v30_conf_dec)
summary(df_gis_ger_raw$v30_conf_pro)
summary(df_gis_ger_raw$v30_conf_res)
summary(df_gis_ger_raw$v30_conf_ask)

summary(df_gis_ger_raw$v32_conf_req)
summary(df_gis_ger_raw$v32_conf_dec)
summary(df_gis_ger_raw$v32_conf_pro)
summary(df_gis_ger_raw$v32_conf_res)
summary(df_gis_ger_raw$v32_conf_ask)

summary(df_gis_ger_raw$v37_conf_req)
summary(df_gis_ger_raw$v37_conf_dec)
summary(df_gis_ger_raw$v37_conf_pro)
summary(df_gis_ger_raw$v37_conf_res)
summary(df_gis_ger_raw$v37_conf_ask)

summary(df_gis_ger_raw$v7_conf_req)
summary(df_gis_ger_raw$v7_conf_dec)
summary(df_gis_ger_raw$v7_conf_pro)
summary(df_gis_ger_raw$v7_conf_res)
summary(df_gis_ger_raw$v7_conf_ask)

summary(df_gis_ger_raw$v12_conf_req)
summary(df_gis_ger_raw$v12_conf_dec)
summary(df_gis_ger_raw$v12_conf_pro)
summary(df_gis_ger_raw$v12_conf_res)
summary(df_gis_ger_raw$v12_conf_ask)






# Experiment 3, Table S8: GERMAN percentage scores -----------------------------------------

df_gis_ger_choice <- df_gis_ger_raw %>%
  dplyr::select(id, matches("^v(7|12|30|32|37)_choice_[A-Za-z]{3}$"))

intent_order <- c("req","dec","pro","res","ask")   # others will go last
video_order  <- c("v30","v32","v37","v7","v12")

pct_ger_by_video_intent <- df_gis_ger_choice %>%
  pivot_longer(-id, names_to = "col", values_to = "val") %>%
  mutate(
    video  = str_extract(col, "^v\\d+"),
    intent = str_extract(col, "(?<=_choice_)[A-Za-z]{3}$"),
    val_num = suppressWarnings(as.numeric(as.character(val)))
  ) %>%
  group_by(video, intent) %>%
  summarise(
    pct_ger_1 = 100 * mean(val_num == 1, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    video  = factor(video, levels = video_order, ordered = TRUE),
    intent = factor(intent, levels = c(intent_order, setdiff(sort(unique(intent)), intent_order)),
                    ordered = TRUE)
  ) %>%
  arrange(video, intent) %>%
  pivot_wider(names_from = intent, values_from = pct_ger_1)

pct_ger_by_video_intent <- pct_ger_by_video_intent %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

pct_ger_by_video_intent <- pct_ger_by_video_intent %>%
  mutate(across(where(is.numeric), ~ paste0(formatC(.x, format = "f", digits = 2), "%")))

# write.csv(pct_ger_by_video_intent, 
#           file = "filepath/pct_ger_by_video_intent.csv", row.names = TRUE )

# Experiment 3, Table S9: USA t-tests within video clips -----------------------------------------------------------

paired_flag <- TRUE  # set FALSE if between-subject

# Define ALL comparisons you listed
tests_usa_withinclips <- list(
  # V7: res
  v7_res_vs_ask = c("v7_conf_res",  "v7_conf_ask"),
  v7_res_vs_req = c("v7_conf_res",  "v7_conf_req"),
  v7_res_vs_dec = c("v7_conf_res",  "v7_conf_dec"),
  v7_res_vs_pro = c("v7_conf_res",  "v7_conf_pro"),
  
  # V12: ask
  v12_ask_vs_res = c("v12_conf_ask", "v12_conf_res"),
  v12_ask_vs_req = c("v12_conf_ask", "v12_conf_req"),
  v12_ask_vs_dec = c("v12_conf_ask", "v12_conf_dec"),
  v12_ask_vs_pro = c("v12_conf_ask", "v12_conf_pro"),
  
  # V30: req
  v30_req_vs_res = c("v30_conf_req", "v30_conf_res"),
  v30_req_vs_ask = c("v30_conf_req", "v30_conf_ask"),
  v30_req_vs_dec = c("v30_conf_req", "v30_conf_dec"),
  v30_req_vs_pro = c("v30_conf_req", "v30_conf_pro"),
  
  # V32: dec
  v32_dec_vs_res = c("v32_conf_dec", "v32_conf_res"),
  v32_dec_vs_ask = c("v32_conf_dec", "v32_conf_ask"),
  v32_dec_vs_req = c("v32_conf_dec", "v32_conf_req"),
  v32_dec_vs_pro = c("v32_conf_dec", "v32_conf_pro"),
  
  # V37: pro
  v37_pro_vs_res = c("v37_conf_pro", "v37_conf_res"),
  v37_pro_vs_ask = c("v37_conf_pro", "v37_conf_ask"),
  v37_pro_vs_req = c("v37_conf_pro", "v37_conf_req"),
  v37_pro_vs_dec = c("v37_conf_pro", "v37_conf_dec")
)

results_usa_withinclips <- do.call(rbind, lapply(names(tests_usa_withinclips), function(comp_name) {
  cols <- tests_usa_withinclips[[comp_name]]
  x <- df_gis_usa_raw[[cols[1]]]
  y <- df_gis_usa_raw[[cols[2]]]
  
  # use complete pairs only
  cc <- complete.cases(x, y)
  x_cc <- x[cc]
  y_cc <- y[cc]
  
  tt <- t.test(x_cc, y_cc, paired = paired_flag)
  
  # Cohen's dz from raw paired differences
  diff <- x_cc - y_cc
  d_z <- mean(diff) / sd(diff)
  
  data.frame(
    comparison = comp_name,
    var1 = cols[1],
    var2 = cols[2],
    t = round(unname(tt$statistic), 2),
    d = round(d_z, 2),                 # <-- replaces df
    p = round(tt$p.value, 3),
    stringsAsFactors = FALSE
  )
}))

results_usa_withinclips
results_usa_withinclips$comparison <- NULL

results_usa_withinclips <- results_usa_withinclips %>%
  separate(var1, into = c("videoclip", "v1_conf", "v1_choice1"), sep = "_", remove = FALSE) %>%
  separate(var2, into = c("v2_clip1", "v2_conf", "v2_choice2"), sep = "_", remove = FALSE)
results_usa_withinclips$var1 <- NULL
results_usa_withinclips$var2 <- NULL
results_usa_withinclips$v1_conf <- NULL
results_usa_withinclips$v2_conf <- NULL
results_usa_withinclips$v2_clip1 <- NULL

map_intent <- c(
  req = "requestive",
  dec = "expressive declarative",
  pro = "spontaneous informative",
  res = "elicited informative",
  ask = "interrogative"
)

results_usa_withinclips <- results_usa_withinclips %>%
  mutate(across(c(v1_choice1, v2_choice2),
                ~ recode(as.character(.x), !!!map_intent, .default = as.character(.x))))

results_usa_withinclips <- results_usa_withinclips %>%
  mutate(videoclip = paste0("V-", v1_choice1))


lvl <- c(
  "requestive",
  "expressive declarative",
  "spontaneous informative",
  "elicited informative",
  "interrogative"
)

results_usa_withinclips <- results_usa_withinclips %>%
  mutate(
    v1_choice1 = factor(v1_choice1, levels = lvl, ordered = TRUE),
    v2_choice2 = factor(v2_choice2, levels = lvl, ordered = TRUE)
  ) %>%
  arrange(v1_choice1, v2_choice2)


# write.xlsx(results_usa_withinclips, file = "results_usa_withinclips.xlsx", overwrite = TRUE)

t.test(df_gis_usa_raw$v7_conf_res, df_gis_usa_raw$v7_conf_ask) #***
t.test(df_gis_usa_raw$v7_conf_res, df_gis_usa_raw$v7_conf_req) #***
t.test(df_gis_usa_raw$v7_conf_res, df_gis_usa_raw$v7_conf_dec) #***
t.test(df_gis_usa_raw$v7_conf_res, df_gis_usa_raw$v7_conf_pro) #***

t.test(df_gis_usa_raw$v37_conf_pro, df_gis_usa_raw$v37_conf_res) #***
t.test(df_gis_usa_raw$v37_conf_pro, df_gis_usa_raw$v37_conf_ask) #***
t.test(df_gis_usa_raw$v37_conf_pro, df_gis_usa_raw$v37_conf_req) #p =.06
t.test(df_gis_usa_raw$v37_conf_pro, df_gis_usa_raw$v37_conf_dec) #***, dec higher

t.test(df_gis_usa_raw$v12_conf_ask, df_gis_usa_raw$v12_conf_res) #**
t.test(df_gis_usa_raw$v12_conf_ask, df_gis_usa_raw$v12_conf_req) #***
t.test(df_gis_usa_raw$v12_conf_ask, df_gis_usa_raw$v12_conf_dec) #***, dec higher
t.test(df_gis_usa_raw$v12_conf_ask, df_gis_usa_raw$v12_conf_pro) #*

t.test(df_gis_usa_raw$v30_conf_req, df_gis_usa_raw$v30_conf_res) #***
t.test(df_gis_usa_raw$v30_conf_req, df_gis_usa_raw$v30_conf_ask) #p=0.01*
t.test(df_gis_usa_raw$v30_conf_req, df_gis_usa_raw$v30_conf_dec) #***, dec higher
t.test(df_gis_usa_raw$v30_conf_req, df_gis_usa_raw$v30_conf_pro) #**

t.test(df_gis_usa_raw$v32_conf_dec, df_gis_usa_raw$v32_conf_res) #***
t.test(df_gis_usa_raw$v32_conf_dec, df_gis_usa_raw$v32_conf_ask) #***
t.test(df_gis_usa_raw$v32_conf_dec, df_gis_usa_raw$v32_conf_req) #***
t.test(df_gis_usa_raw$v32_conf_dec, df_gis_usa_raw$v32_conf_pro) #***


# Experiment 3, Table S10: GERMAN t-tests within video clips -----------------------------------------------------------



paired_flag <- TRUE  # set FALSE if between-subject

# Define ALL comparisons you listed
tests_ger_withinclips <- list(
  # V7: res
  v7_res_vs_ask = c("v7_conf_res",  "v7_conf_ask"),
  v7_res_vs_req = c("v7_conf_res",  "v7_conf_req"),
  v7_res_vs_dec = c("v7_conf_res",  "v7_conf_dec"),
  v7_res_vs_pro = c("v7_conf_res",  "v7_conf_pro"),
  
  # V12: ask
  v12_ask_vs_res = c("v12_conf_ask", "v12_conf_res"),
  v12_ask_vs_req = c("v12_conf_ask", "v12_conf_req"),
  v12_ask_vs_dec = c("v12_conf_ask", "v12_conf_dec"),
  v12_ask_vs_pro = c("v12_conf_ask", "v12_conf_pro"),
  
  # V30: req
  v30_req_vs_res = c("v30_conf_req", "v30_conf_res"),
  v30_req_vs_ask = c("v30_conf_req", "v30_conf_ask"),
  v30_req_vs_dec = c("v30_conf_req", "v30_conf_dec"),
  v30_req_vs_pro = c("v30_conf_req", "v30_conf_pro"),
  
  # V32: dec
  v32_dec_vs_res = c("v32_conf_dec", "v32_conf_res"),
  v32_dec_vs_ask = c("v32_conf_dec", "v32_conf_ask"),
  v32_dec_vs_req = c("v32_conf_dec", "v32_conf_req"),
  v32_dec_vs_pro = c("v32_conf_dec", "v32_conf_pro"),
  
  # V37: pro
  v37_pro_vs_res = c("v37_conf_pro", "v37_conf_res"),
  v37_pro_vs_ask = c("v37_conf_pro", "v37_conf_ask"),
  v37_pro_vs_req = c("v37_conf_pro", "v37_conf_req"),
  v37_pro_vs_dec = c("v37_conf_pro", "v37_conf_dec")
)

results_ger_withinclips <- do.call(rbind, lapply(names(tests_ger_withinclips), function(comp_name) {
  cols <- tests_ger_withinclips[[comp_name]]
  x <- df_gis_ger_raw[[cols[1]]]
  y <- df_gis_ger_raw[[cols[2]]]
  
  # use complete pairs only
  cc <- complete.cases(x, y)
  x_cc <- x[cc]
  y_cc <- y[cc]
  
  tt <- t.test(x_cc, y_cc, paired = paired_flag)
  
  # Cohen's dz from raw paired differences
  diff <- x_cc - y_cc
  d_z <- mean(diff) / sd(diff)
  
  data.frame(
    comparison = comp_name,
    var1 = cols[1],
    var2 = cols[2],
    t = round(unname(tt$statistic), 2),
    d = round(d_z, 2),                 # <-- replaces df
    p = round(tt$p.value, 3),
    stringsAsFactors = FALSE
  )
}))

results_ger_withinclips
results_ger_withinclips$comparison <- NULL

results_ger_withinclips <- results_ger_withinclips %>%
  separate(var1, into = c("videoclip", "v1_conf", "v1_choice1"), sep = "_", remove = FALSE) %>%
  separate(var2, into = c("v2_clip1", "v2_conf", "v2_choice2"), sep = "_", remove = FALSE)
results_ger_withinclips$var1 <- NULL
results_ger_withinclips$var2 <- NULL
results_ger_withinclips$v1_conf <- NULL
results_ger_withinclips$v2_conf <- NULL
results_ger_withinclips$v2_clip1 <- NULL

map_intent <- c(
  req = "requestive",
  dec = "expressive declarative",
  pro = "spontaneous informative",
  res = "elicited informative",
  ask = "interrogative"
)

results_ger_withinclips <- results_ger_withinclips %>%
  mutate(across(c(v1_choice1, v2_choice2),
                ~ recode(as.character(.x), !!!map_intent, .default = as.character(.x))))

results_ger_withinclips <- results_ger_withinclips %>%
  mutate(videoclip = paste0("V-", v1_choice1))


lvl <- c(
  "requestive",
  "expressive declarative",
  "spontaneous informative",
  "elicited informative",
  "interrogative"
)

results_ger_withinclips <- results_ger_withinclips %>%
  mutate(
    v1_choice1 = factor(v1_choice1, levels = lvl, ordered = TRUE),
    v2_choice2 = factor(v2_choice2, levels = lvl, ordered = TRUE)
  ) %>%
  arrange(v1_choice1, v2_choice2)


# write.xlsx(results_ger_withinclips, file = "results_ger_withinclips.xlsx", overwrite = TRUE)


t.test(df_gis_ger_raw$v7_conf_res, df_gis_ger_raw$v7_conf_ask) #***
t.test(df_gis_ger_raw$v7_conf_res, df_gis_ger_raw$v7_conf_req) #***
t.test(df_gis_ger_raw$v7_conf_res, df_gis_ger_raw$v7_conf_dec) #***
t.test(df_gis_ger_raw$v7_conf_res, df_gis_ger_raw$v7_conf_pro) #***

t.test(df_gis_ger_raw$v37_conf_pro, df_gis_ger_raw$v37_conf_res) #***
t.test(df_gis_ger_raw$v37_conf_pro, df_gis_ger_raw$v37_conf_ask) #***
t.test(df_gis_ger_raw$v37_conf_pro, df_gis_ger_raw$v37_conf_req) #***
t.test(df_gis_ger_raw$v37_conf_pro, df_gis_ger_raw$v37_conf_dec) #p = 0.90

t.test(df_gis_ger_raw$v12_conf_ask, df_gis_ger_raw$v12_conf_res) #***
t.test(df_gis_ger_raw$v12_conf_ask, df_gis_ger_raw$v12_conf_req) #***
t.test(df_gis_ger_raw$v12_conf_ask, df_gis_ger_raw$v12_conf_dec) #p=0.20
t.test(df_gis_ger_raw$v12_conf_ask, df_gis_ger_raw$v12_conf_pro) #***

t.test(df_gis_ger_raw$v30_conf_req, df_gis_ger_raw$v30_conf_res) #***
t.test(df_gis_ger_raw$v30_conf_req, df_gis_ger_raw$v30_conf_ask) #***
t.test(df_gis_ger_raw$v30_conf_req, df_gis_ger_raw$v30_conf_dec) #*
t.test(df_gis_ger_raw$v30_conf_req, df_gis_ger_raw$v30_conf_pro) #***

t.test(df_gis_ger_raw$v32_conf_dec, df_gis_ger_raw$v32_conf_res) #***
t.test(df_gis_ger_raw$v32_conf_dec, df_gis_ger_raw$v32_conf_ask) #***
t.test(df_gis_ger_raw$v32_conf_dec, df_gis_ger_raw$v32_conf_req) #***
t.test(df_gis_ger_raw$v32_conf_dec, df_gis_ger_raw$v32_conf_pro) #***


# Experiment 3, Table S11: USA t-tests across clips --------------------------------------------------------------

paired_flag <- TRUE  # set FALSE if between-subject

# UPDATED: across-clip comparisons within the SAME intent label
tests_usa_acrossclips <- list(
  # res across clips
  v7_res_vs_v12_res = c("v7_conf_res",  "v12_conf_res"),
  v7_res_vs_v30_res = c("v7_conf_res",  "v30_conf_res"),
  v7_res_vs_v32_res = c("v7_conf_res",  "v32_conf_res"),
  v7_res_vs_v37_res = c("v7_conf_res",  "v37_conf_res"),
  
  # ask across clips
  v12_ask_vs_v7_ask  = c("v12_conf_ask", "v7_conf_ask"),
  v12_ask_vs_v30_ask = c("v12_conf_ask", "v30_conf_ask"),
  v12_ask_vs_v32_ask = c("v12_conf_ask", "v32_conf_ask"),
  v12_ask_vs_v37_ask = c("v12_conf_ask", "v37_conf_ask"),
  
  # req across clips
  v30_req_vs_v7_req  = c("v30_conf_req", "v7_conf_req"),
  v30_req_vs_v12_req = c("v30_conf_req", "v12_conf_req"),
  v30_req_vs_v32_req = c("v30_conf_req", "v32_conf_req"),
  v30_req_vs_v37_req = c("v30_conf_req", "v37_conf_req"),
  
  # dec across clips
  v32_dec_vs_v7_dec  = c("v32_conf_dec", "v7_conf_dec"),
  v32_dec_vs_v12_dec = c("v32_conf_dec", "v12_conf_dec"),
  v32_dec_vs_v30_dec = c("v32_conf_dec", "v30_conf_dec"),
  v32_dec_vs_v37_dec = c("v32_conf_dec", "v37_conf_dec"),
  
  # pro across clips
  v37_pro_vs_v7_pro  = c("v37_conf_pro", "v7_conf_pro"),
  v37_pro_vs_v12_pro = c("v37_conf_pro", "v12_conf_pro"),
  v37_pro_vs_v30_pro = c("v37_conf_pro", "v30_conf_pro"),
  v37_pro_vs_v32_pro = c("v37_conf_pro", "v32_conf_pro")
)

results_usa_acrossclips <- do.call(rbind, lapply(names(tests_usa_acrossclips), function(comp_name) {
  cols <- tests_usa_acrossclips[[comp_name]]
  x <- df_gis_usa_raw[[cols[1]]]
  y <- df_gis_usa_raw[[cols[2]]]
  
  cc <- complete.cases(x, y)
  x_cc <- x[cc]
  y_cc <- y[cc]
  
  tt <- t.test(x_cc, y_cc, paired = paired_flag)
  
  diff <- x_cc - y_cc
  dz <- mean(diff) / sd(diff)  
  
  data.frame(
    comparison = comp_name,
    var1 = cols[1],
    var2 = cols[2],
    t = round(unname(tt$statistic), 2),
    d = round(dz, 2),
    p = round(tt$p.value, 3),
    stringsAsFactors = FALSE
  )
}))


map_intent <- c(
  req = "requestive",
  dec = "expressive declarative",
  pro = "spontaneous informative",
  res = "elicited informative",
  ask = "interrogative"
)

results_usa_acrossclips <- results_usa_acrossclips %>%
  mutate(
    across(comparison, ~ case_when(
      str_detect(.x, "req") ~ "Requestive",
      str_detect(.x, "dec") ~ "Expressive declarative",
      str_detect(.x, "pro") ~ "Spontaneous informative",
      str_detect(.x, "res") ~ "Elicited informative",
      str_detect(.x, "ask") ~ "Interrogative",
      TRUE ~ as.character(.x)
    ))
  )


results_usa_acrossclips <- results_usa_acrossclips %>%
  mutate(
    across(c(var1, var2), ~ case_when(
      str_detect(str_to_lower(as.character(.x)), "v7")  ~ "V-Elicited informative",
      str_detect(str_to_lower(as.character(.x)), "v12") ~ "V-Interrogative",
      str_detect(str_to_lower(as.character(.x)), "v30") ~ "V-Requestive",
      str_detect(str_to_lower(as.character(.x)), "v32") ~ "V-Expressive declarative",
      str_detect(str_to_lower(as.character(.x)), "v37") ~ "V-Spontaneous informative",
      TRUE ~ as.character(.x)
    ))
  )

lvl <- c(
  "V-Requestive",
  "V-Expressive declarative",
  "V-Spontaneous informative",
  "V-Elicited informative",
  "V-Interrogative"
)

results_usa_acrossclips <- results_usa_acrossclips %>%
  mutate(
    var2 = factor(var2, levels = lvl, ordered = TRUE),
    var1 = factor(var1, levels = lvl, ordered = TRUE)
  ) %>%
  arrange(var1, var2)

# write.xlsx(results_usa_acrossclips, file = "t_test_results_usa_acrossclips.xlsx", overwrite = TRUE)

t.test(df_gis_usa_raw$v7_conf_res, df_gis_usa_raw$v12_conf_res) #***
t.test(df_gis_usa_raw$v7_conf_res, df_gis_usa_raw$v30_conf_res) #***
t.test(df_gis_usa_raw$v7_conf_res, df_gis_usa_raw$v32_conf_res) #***
t.test(df_gis_usa_raw$v7_conf_res, df_gis_usa_raw$v37_conf_res) #***

t.test(df_gis_usa_raw$v12_conf_ask, df_gis_usa_raw$v7_conf_ask) #***
t.test(df_gis_usa_raw$v12_conf_ask, df_gis_usa_raw$v30_conf_ask) #p = 0.2
t.test(df_gis_usa_raw$v12_conf_ask, df_gis_usa_raw$v32_conf_ask) #***
t.test(df_gis_usa_raw$v12_conf_ask, df_gis_usa_raw$v37_conf_ask) #***

t.test(df_gis_usa_raw$v30_conf_req, df_gis_usa_raw$v7_conf_req) #***
t.test(df_gis_usa_raw$v30_conf_req, df_gis_usa_raw$v12_conf_req) #***
t.test(df_gis_usa_raw$v30_conf_req, df_gis_usa_raw$v32_conf_req) #***, dec higher
t.test(df_gis_usa_raw$v30_conf_req, df_gis_usa_raw$v37_conf_req) #nonsig, p = 0.39

t.test(df_gis_usa_raw$v32_conf_dec, df_gis_usa_raw$v7_conf_dec) #***
t.test(df_gis_usa_raw$v32_conf_dec, df_gis_usa_raw$v12_conf_dec) #0.61
t.test(df_gis_usa_raw$v32_conf_dec, df_gis_usa_raw$v30_conf_dec) #~.38
t.test(df_gis_usa_raw$v32_conf_dec, df_gis_usa_raw$v37_conf_dec) #nonsig, 0.56

t.test(df_gis_usa_raw$v37_conf_pro, df_gis_usa_raw$v7_conf_pro) #***
t.test(df_gis_usa_raw$v37_conf_pro, df_gis_usa_raw$v12_conf_pro) #***
t.test(df_gis_usa_raw$v37_conf_pro, df_gis_usa_raw$v30_conf_pro) #***
t.test(df_gis_usa_raw$v37_conf_pro, df_gis_usa_raw$v32_conf_pro) #**


# Experiment 3, Table S12: GERMAN t-tests across clips ------------------------------------------------

paired_flag <- TRUE  # set FALSE if between-subject

# across-clip comparisons within the SAME intent label
tests_ger_acrossclips <- list(
  # res across clips
  v7_res_vs_v12_res = c("v7_conf_res",  "v12_conf_res"),
  v7_res_vs_v30_res = c("v7_conf_res",  "v30_conf_res"),
  v7_res_vs_v32_res = c("v7_conf_res",  "v32_conf_res"),
  v7_res_vs_v37_res = c("v7_conf_res",  "v37_conf_res"),
  
  # ask across clips
  v12_ask_vs_v7_ask  = c("v12_conf_ask", "v7_conf_ask"),
  v12_ask_vs_v30_ask = c("v12_conf_ask", "v30_conf_ask"),
  v12_ask_vs_v32_ask = c("v12_conf_ask", "v32_conf_ask"),
  v12_ask_vs_v37_ask = c("v12_conf_ask", "v37_conf_ask"),
  
  # req across clips
  v30_req_vs_v7_req  = c("v30_conf_req", "v7_conf_req"),
  v30_req_vs_v12_req = c("v30_conf_req", "v12_conf_req"),
  v30_req_vs_v32_req = c("v30_conf_req", "v32_conf_req"),
  v30_req_vs_v37_req = c("v30_conf_req", "v37_conf_req"),
  
  # dec across clips
  v32_dec_vs_v7_dec  = c("v32_conf_dec", "v7_conf_dec"),
  v32_dec_vs_v12_dec = c("v32_conf_dec", "v12_conf_dec"),
  v32_dec_vs_v30_dec = c("v32_conf_dec", "v30_conf_dec"),
  v32_dec_vs_v37_dec = c("v32_conf_dec", "v37_conf_dec"),
  
  # pro across clips
  v37_pro_vs_v7_pro  = c("v37_conf_pro", "v7_conf_pro"),
  v37_pro_vs_v12_pro = c("v37_conf_pro", "v12_conf_pro"),
  v37_pro_vs_v30_pro = c("v37_conf_pro", "v30_conf_pro"),
  v37_pro_vs_v32_pro = c("v37_conf_pro", "v32_conf_pro")
)

results_ger_acrossclips <- do.call(rbind, lapply(names(tests_ger_acrossclips), function(comp_name) {
  cols <- tests_ger_acrossclips[[comp_name]]
  x <- df_gis_ger_raw[[cols[1]]]
  y <- df_gis_ger_raw[[cols[2]]]
  
  cc <- complete.cases(x, y)
  x_cc <- x[cc]
  y_cc <- y[cc]
  
  tt <- t.test(x_cc, y_cc, paired = paired_flag)
  
  diff <- x_cc - y_cc
  dz <- mean(diff) / sd(diff)   # Cohen's dz from raw data
  
  data.frame(
    comparison = comp_name,
    var1 = cols[1],
    var2 = cols[2],
    t = round(unname(tt$statistic), 2),
    d = round(dz, 2),
    p = round(tt$p.value, 3),
    stringsAsFactors = FALSE
  )
}))


map_intent <- c(
  req = "requestive",
  dec = "expressive declarative",
  pro = "spontaneous informative",
  res = "elicited informative",
  ask = "interrogative"
)

results_ger_acrossclips <- results_ger_acrossclips %>%
  mutate(
    across(comparison, ~ case_when(
      str_detect(.x, "req") ~ "Requestive",
      str_detect(.x, "dec") ~ "Expressive declarative",
      str_detect(.x, "pro") ~ "Spontaneous informative",
      str_detect(.x, "res") ~ "Elicited informative",
      str_detect(.x, "ask") ~ "Interrogative",
      TRUE ~ as.character(.x)
    ))
  )


results_ger_acrossclips <- results_ger_acrossclips %>%
  mutate(
    across(c(var1, var2), ~ case_when(
      str_detect(str_to_lower(as.character(.x)), "v7")  ~ "V-Elicited informative",
      str_detect(str_to_lower(as.character(.x)), "v12") ~ "V-Interrogative",
      str_detect(str_to_lower(as.character(.x)), "v30") ~ "V-Requestive",
      str_detect(str_to_lower(as.character(.x)), "v32") ~ "V-Expressive declarative",
      str_detect(str_to_lower(as.character(.x)), "v37") ~ "V-Spontaneous informative",
      TRUE ~ as.character(.x)
    ))
  )

lvl <- c(
  "V-Requestive",
  "V-Expressive declarative",
  "V-Spontaneous informative",
  "V-Elicited informative",
  "V-Interrogative"
)

results_ger_acrossclips <- results_ger_acrossclips %>%
  mutate(
    var2 = factor(var2, levels = lvl, ordered = TRUE),
    var1 = factor(var1, levels = lvl, ordered = TRUE)
  ) %>%
  arrange(var1, var2)

# write.xlsx(results_ger_acrossclips, file = "t_test_results_ger_acrossclips.xlsx", overwrite = TRUE)


t.test(df_gis_ger_raw$v7_conf_res, df_gis_ger_raw$v12_conf_res) #***
t.test(df_gis_ger_raw$v7_conf_res, df_gis_ger_raw$v30_conf_res) #***
t.test(df_gis_ger_raw$v7_conf_res, df_gis_ger_raw$v32_conf_res) #***
t.test(df_gis_ger_raw$v7_conf_res, df_gis_ger_raw$v37_conf_res) #***

t.test(df_gis_ger_raw$v12_conf_ask, df_gis_ger_raw$v7_conf_ask) #***
t.test(df_gis_ger_raw$v12_conf_ask, df_gis_ger_raw$v30_conf_ask) #***
t.test(df_gis_ger_raw$v12_conf_ask, df_gis_ger_raw$v32_conf_ask) #***
t.test(df_gis_ger_raw$v12_conf_ask, df_gis_ger_raw$v37_conf_ask) #***

t.test(df_gis_ger_raw$v30_conf_req, df_gis_ger_raw$v7_conf_req) #***
t.test(df_gis_ger_raw$v30_conf_req, df_gis_ger_raw$v12_conf_req) #***
t.test(df_gis_ger_raw$v30_conf_req, df_gis_ger_raw$v32_conf_req) #***, dec higher
t.test(df_gis_ger_raw$v30_conf_req, df_gis_ger_raw$v37_conf_req) #nonsig, p = 0.28

t.test(df_gis_ger_raw$v32_conf_dec, df_gis_ger_raw$v7_conf_dec) #***
t.test(df_gis_ger_raw$v32_conf_dec, df_gis_ger_raw$v12_conf_dec) #0.27
t.test(df_gis_ger_raw$v32_conf_dec, df_gis_ger_raw$v30_conf_dec) #0.43
t.test(df_gis_ger_raw$v32_conf_dec, df_gis_ger_raw$v37_conf_dec) #0.40

t.test(df_gis_ger_raw$v37_conf_pro, df_gis_ger_raw$v7_conf_pro) #***
t.test(df_gis_ger_raw$v37_conf_pro, df_gis_ger_raw$v12_conf_pro) #***
t.test(df_gis_ger_raw$v37_conf_pro, df_gis_ger_raw$v30_conf_pro) #***
t.test(df_gis_ger_raw$v37_conf_pro, df_gis_ger_raw$v32_conf_pro) #**

# Experiment 2, Table S13: ANOVAS testing effects of caregiving experience among students -----------
df_gis_exp2_raw$care_exp <- as.factor(df_gis_exp2_raw$care_exp)

aovreq <- aov(v30_conf_req ~ care_exp, data = df_gis_exp2_raw)
aovdec <- aov(v32_conf_dec ~ care_exp, data = df_gis_exp2_raw)
aovpro <- aov(v37_conf_pro ~ care_exp, data = df_gis_exp2_raw)
aovres <- aov(v7_conf_res ~ care_exp, data = df_gis_exp2_raw)
aovask <- aov(v12_conf_ask ~ care_exp, data = df_gis_exp2_raw)

aov_models <- list(
  aovreq = aov(v30_conf_req ~ care_exp, data = df_gis_exp2_raw),
  aovdec = aov(v32_conf_dec ~ care_exp, data = df_gis_exp2_raw),
  aovpro = aov(v37_conf_pro ~ care_exp, data = df_gis_exp2_raw),
  aovres = aov(v7_conf_res  ~ care_exp, data = df_gis_exp2_raw),
  aovask = aov(v12_conf_ask ~ care_exp, data = df_gis_exp2_raw)
)

aov_table <- dplyr::bind_rows(lapply(names(aov_models), function(nm) {
  broom::tidy(aov_models[[nm]]) %>%
    dplyr::filter(term == "care_exp") %>%
    dplyr::mutate(outcome = nm) %>%
    dplyr::select(outcome, df, statistic, p.value)
})) %>%
  dplyr::rename(F = statistic, p = p.value) %>%
  dplyr::mutate(
    F = round(F, 2),
    p = round(p, 3)
  )

aov_table

eta_table <- dplyr::bind_rows(lapply(names(aov_models), function(nm) {
  
  eta <- effectsize::eta_squared(aov_models[[nm]], partial = TRUE)
  
  # keep the row for care_exp
  eta <- eta[eta$Parameter == "care_exp", , drop = FALSE]
  
  # eta_squared() will return either Eta2_partial or Eta2 depending on design
  eta_val <- if ("Eta2_partial" %in% names(eta)) eta$Eta2_partial else eta$Eta2
  
  data.frame(
    outcome = nm,
    eta2 = round(as.numeric(eta_val), 3),
    stringsAsFactors = FALSE
  )
}))

aov_table2 <- left_join(aov_table, eta_table, by = "outcome")
aov_table2$p <- round(aov_table2$p, 2)
aov_table2$eta2 <- round(aov_table2$eta2, 2)

# write.xlsx(aov_table2, file = "aov_table2.xlsx", overwrite = TRUE)






# Experiment 3, Table S14: Regressions predicting confidence level, USA + GERMAN parents vs. exp2 -----------
df_gis_exp2_raw$student <- 1
df_gis_ger_usa_raw$student <- 0
df_gis_ger_usa_raw$id <- as.factor(df_gis_ger_usa_raw$id)
df_gis_exp2_raw$id <- as.factor(df_gis_exp2_raw$id)
df_gis_ger_usa_raw$participant_age <- df_gis_ger_usa_raw$parent_age

df_gis_exp2_ger_usa_raw <- full_join(df_gis_exp2_raw, df_gis_ger_usa_raw)
dim(df_gis_exp2_ger_usa_raw) 
76+53+37 #166 in total 

t.test(df_gis_exp2_ger_usa_raw$participant_age ~ df_gis_exp2_ger_usa_raw$student)

m_stu_prt_v7 <- lm(df_gis_exp2_ger_usa_raw$v7_conf_res ~ df_gis_exp2_ger_usa_raw$student + df_gis_exp2_ger_usa_raw$participant_age) 
summary(m_stu_prt_v7) 

m_stu_prt_v12 <- lm(df_gis_exp2_ger_usa_raw$v12_conf_ask ~ df_gis_exp2_ger_usa_raw$student + df_gis_exp2_ger_usa_raw$participant_age) 
summary(m_stu_prt_v12) 

m_stu_prt_v30 <- lm(df_gis_exp2_ger_usa_raw$v30_conf_req ~ df_gis_exp2_ger_usa_raw$student + df_gis_exp2_ger_usa_raw$participant_age) 
summary(m_stu_prt_v30) 

m_stu_prt_v32 <- lm(df_gis_exp2_ger_usa_raw$v32_conf_dec ~ df_gis_exp2_ger_usa_raw$student + df_gis_exp2_ger_usa_raw$participant_age) 
summary(m_stu_prt_v32) 

m_stu_prt_v37 <- lm(df_gis_exp2_ger_usa_raw$v37_conf_pro ~ df_gis_exp2_ger_usa_raw$student + df_gis_exp2_ger_usa_raw$participant_age) 
summary(m_stu_prt_v37) 

mods_exp2_exp3 <- list(
  m_exp2_exp3_v7  = lm(v7_conf_res ~ student + participant_age, data = df_gis_exp2_ger_usa_raw),
  m_exp2_exp3_v12 = lm(v12_conf_ask ~ student + participant_age, data = df_gis_exp2_ger_usa_raw),
  m_exp2_exp3_v30 = lm(v30_conf_req ~ student + participant_age, data = df_gis_exp2_ger_usa_raw),
  m_exp2_exp3_v32 = lm(v32_conf_dec ~ student + participant_age, data = df_gis_exp2_ger_usa_raw),
  m_exp2_exp3_v37 = lm(v37_conf_pro ~ student + participant_age, data = df_gis_exp2_ger_usa_raw)
)

# Build table: coefficient-level stats + model-level stats appended
lm_table_exp2_exp3 <- imap_dfr(mods_exp2_exp3, function(m, outcome_name) {
  
  coef_tab <- broom::tidy(m, conf.int = TRUE) %>%
    mutate(
      outcome   = outcome_name,
      estimate  = round(estimate, 2),
      std.error = round(std.error, 2),
      statistic = round(statistic, 2),   # t for coefficient
      p.value   = round(p.value, 2),
      conf.low  = round(conf.low, 2),
      conf.high = round(conf.high, 2)
    )
  
  fit_tab <- broom::glance(m) %>%
    transmute(
      outcome   = outcome_name,
      N         = nobs(m),
      r2        = round(r.squared, 2),
      adj_r2    = round(adj.r.squared, 2),
      F         = round(statistic, 2),   # F for overall model
      df1       = df,
      df2       = df.residual,
      p_model   = round(p.value, 2)
    )
  
  left_join(coef_tab, fit_tab, by = "outcome")
})

# Keep only student + age rows; add readable labels; order columns
lm_table_exp2_exp3 <- lm_table_exp2_exp3 %>%
  dplyr::filter(term %in% c("student", "participant_age")) %>%
  dplyr::mutate(term = dplyr::recode(term,
                                     student = "Group (student vs parent)",
                                     participant_age = "Participant age")) %>%
  dplyr::select(outcome, term,
                estimate, std.error, statistic, p.value, conf.low, conf.high,
                F, df1, df2, p_model, r2, adj_r2, N)

lm_table_exp2_exp3 <- lm_table_exp2_exp3 %>%
  mutate(
    outcome = case_when(
      str_detect(str_to_lower(outcome), "v7")  ~ "V-Elicited informative",
      str_detect(str_to_lower(outcome), "v12") ~ "V-Interrogative",
      str_detect(str_to_lower(outcome), "v30") ~ "V-Requestive",
      str_detect(str_to_lower(outcome), "v32") ~ "V-Expressive declarative",
      str_detect(str_to_lower(outcome), "v37") ~ "V-Spontaneous informative",
      TRUE ~ outcome
    )
  )

lm_table_exp2_exp3 <- lm_table_exp2_exp3 %>%
  mutate(Model = paste0("Model ", rep(1:5, each = 2))) %>%
  relocate(Model, .before = 1)

lm_table_exp2_exp3 <- lm_table_exp2_exp3 %>%
  mutate(df = paste0("(", df1, ", ", df2, ")")) %>%
  dplyr::select(-df1, -df2)

lm_table_exp2_exp3 <- lm_table_exp2_exp3 %>%
  mutate(CI = paste0("[", conf.low, ", ", conf.high, "]")) %>%
  dplyr::select(-conf.low, -conf.high)

lm_table_exp2_exp3 <- lm_table_exp2_exp3 %>%
  relocate(
    Model, outcome, term, estimate, CI, std.error, p.value,
    F, p_model, r2, df,
    .before = 1
  )

outcome_order <- c(
  "V-Requestive",
  "V-Expressive declarative",
  "V-Spontaneous informative",
  "V-Elicited informative",
  "V-Interrogative"
)

lm_table_exp2_exp3 <- lm_table_exp2_exp3 %>%
  mutate(outcome = factor(outcome, levels = outcome_order, ordered = TRUE)) %>%
  arrange(outcome, Model, term)

# write.xlsx(lm_table_exp2_exp3, file = "lm_table_exp2_exp3.xlsx", overwrite = TRUE)

# Experiment 3: TOST exp 2 students vs. USA + GERMAN parents ---------------------------------------------

# v7_conf_res
x <- df_gis_exp2_ger_usa_raw$v7_conf_res[df_gis_exp2_ger_usa_raw$student == 1]  # students
y <- df_gis_exp2_ger_usa_raw$v7_conf_res[df_gis_exp2_ger_usa_raw$student == 0]  # parents

TOSTER::tsum_TOST(
  m1 = mean(x), m2 = mean(y),
  sd1 = sd(x),  sd2 = sd(y),
  n1 = length(x), n2 = length(y),
  low_eqbound  = -0.50,
  high_eqbound =  0.50,
  eqbound_type = "SMD",   # <-- key for Cohen's d bounds
  alpha = 0.05,
  var.equal = FALSE
)

# v12_conf_ask
x <- df_gis_exp2_ger_usa_raw$v12_conf_ask[df_gis_exp2_ger_usa_raw$student == 1]  # students
y <- df_gis_exp2_ger_usa_raw$v12_conf_ask[df_gis_exp2_ger_usa_raw$student == 0]  # parents

TOSTER::tsum_TOST(
  m1 = mean(x), m2 = mean(y),
  sd1 = sd(x),  sd2 = sd(y),
  n1 = length(x), n2 = length(y),
  low_eqbound  = -0.50,
  high_eqbound =  0.50,
  eqbound_type = "SMD",   # <-- key for Cohen's d bounds
  alpha = 0.05,
  var.equal = FALSE
)

# v30_conf_req
x <- df_gis_exp2_ger_usa_raw$v30_conf_req[df_gis_exp2_ger_usa_raw$student == 1]  # students
y <- df_gis_exp2_ger_usa_raw$v30_conf_req[df_gis_exp2_ger_usa_raw$student == 0]  # parents

TOSTER::tsum_TOST(
  m1 = mean(x), m2 = mean(y),
  sd1 = sd(x),  sd2 = sd(y),
  n1 = length(x), n2 = length(y),
  low_eqbound  = -0.50,
  high_eqbound =  0.50,
  eqbound_type = "SMD",   # <-- key for Cohen's d bounds
  alpha = 0.05,
  var.equal = FALSE
)

# v32_conf_dec
x <- df_gis_exp2_ger_usa_raw$v32_conf_dec[df_gis_exp2_ger_usa_raw$student == 1]  # students
y <- df_gis_exp2_ger_usa_raw$v32_conf_dec[df_gis_exp2_ger_usa_raw$student == 0]  # parents

TOSTER::tsum_TOST(
  m1 = mean(x), m2 = mean(y),
  sd1 = sd(x),  sd2 = sd(y),
  n1 = length(x), n2 = length(y),
  low_eqbound  = -0.50,
  high_eqbound =  0.50,
  eqbound_type = "SMD",   # <-- key for Cohen's d bounds
  alpha = 0.05,
  var.equal = FALSE
)

# v37_conf_pro

x <- df_gis_exp2_ger_usa_raw$v37_conf_pro[df_gis_exp2_ger_usa_raw$student == 1]  # students
y <- df_gis_exp2_ger_usa_raw$v37_conf_pro[df_gis_exp2_ger_usa_raw$student == 0]  # parents

TOSTER::tsum_TOST(
  m1 = mean(x), m2 = mean(y),
  sd1 = sd(x),  sd2 = sd(y),
  n1 = length(x), n2 = length(y),
  low_eqbound  = -0.50,
  high_eqbound =  0.50,
  eqbound_type = "SMD",   # <-- key for Cohen's d bounds
  alpha = 0.05,
  var.equal = FALSE
)


# Experiment 3, Table S15: Regressions predicting confidence level, USA parents vs. exp2 -----------

df_gis_exp2_raw$student <- 1
df_gis_usa_raw$student <- 0
df_gis_usa_raw$id <- as.factor(df_gis_usa_raw$id)
df_gis_exp2_raw$id <- as.factor(df_gis_exp2_raw$id)
df_gis_usa_raw$participant_age <- df_gis_usa_raw$parent_age
df_gis_exp2_usa_raw <- full_join(df_gis_exp2_raw, df_gis_usa_raw)
dim(df_gis_exp2_usa_raw) 
76+53 #129 in total 

t.test(df_gis_exp2_usa_raw$participant_age ~ df_gis_exp2_usa_raw$student)

m_exp2_usa_v7 <- lm(df_gis_exp2_usa_raw$v7_conf_res ~ df_gis_exp2_usa_raw$student + df_gis_exp2_usa_raw$participant_age) 
summary(m_exp2_usa_v7) 

m_exp2_usa_v12 <- lm(df_gis_exp2_usa_raw$v12_conf_ask ~ df_gis_exp2_usa_raw$student + df_gis_exp2_usa_raw$participant_age) 
summary(m_exp2_usa_v12) 

m_exp2_usa_v30 <- lm(df_gis_exp2_usa_raw$v30_conf_req ~ df_gis_exp2_usa_raw$student + df_gis_exp2_usa_raw$participant_age) 
summary(m_exp2_usa_v30) 

m_exp2_usa_v32 <- lm(df_gis_exp2_usa_raw$v32_conf_dec ~ df_gis_exp2_usa_raw$student + df_gis_exp2_usa_raw$participant_age) 
summary(m_exp2_usa_v32) 

m_exp2_usa_v37 <- lm(df_gis_exp2_usa_raw$v37_conf_pro ~ df_gis_exp2_usa_raw$student + df_gis_exp2_usa_raw$participant_age) 
summary(m_exp2_usa_v37) 

mods_exp2_usa <- list(
  m_exp2_usa_v7  = lm(v7_conf_res ~ student + participant_age, data = df_gis_exp2_usa_raw),
  m_exp2_usa_v12 = lm(v12_conf_ask ~ student + participant_age, data = df_gis_exp2_usa_raw),
  m_exp2_usa_v30 = lm(v30_conf_req ~ student + participant_age, data = df_gis_exp2_usa_raw),
  m_exp2_usa_v32 = lm(v32_conf_dec ~ student + participant_age, data = df_gis_exp2_usa_raw),
  m_exp2_usa_v37 = lm(v37_conf_pro ~ student + participant_age, data = df_gis_exp2_usa_raw)
)

# Build table: coefficient-level stats + model-level stats appended
lm_table_exp2_usa <- imap_dfr(mods_exp2_usa, function(m, outcome_name) {
  
  coef_tab <- broom::tidy(m, conf.int = TRUE) %>%
    mutate(
      outcome   = outcome_name,
      estimate  = round(estimate, 2),
      std.error = round(std.error, 2),
      statistic = round(statistic, 2),   # t for coefficient
      p.value   = round(p.value, 2),
      conf.low  = round(conf.low, 2),
      conf.high = round(conf.high, 2)
    )
  
  fit_tab <- broom::glance(m) %>%
    transmute(
      outcome   = outcome_name,
      N         = nobs(m),
      r2        = round(r.squared, 2),
      adj_r2    = round(adj.r.squared, 2),
      F         = round(statistic, 2),   # F for overall model
      df1       = df,
      df2       = df.residual,
      p_model   = round(p.value, 2)
    )
  
  left_join(coef_tab, fit_tab, by = "outcome")
})

# Keep only student + age rows; add readable labels; order columns
lm_table_exp2_usa <- lm_table_exp2_usa %>%
  dplyr::filter(term %in% c("student", "participant_age")) %>%
  dplyr::mutate(term = dplyr::recode(term,
                                     student = "Group (student vs parent)",
                                     participant_age = "Participant age")) %>%
  dplyr::select(outcome, term,
                estimate, std.error, statistic, p.value, conf.low, conf.high,
                F, df1, df2, p_model, r2, adj_r2, N)

lm_table_exp2_usa <- lm_table_exp2_usa %>%
  mutate(
    outcome = case_when(
      str_detect(str_to_lower(outcome), "v7")  ~ "V-Elicited informative",
      str_detect(str_to_lower(outcome), "v12") ~ "V-Interrogative",
      str_detect(str_to_lower(outcome), "v30") ~ "V-Requestive",
      str_detect(str_to_lower(outcome), "v32") ~ "V-Expressive declarative",
      str_detect(str_to_lower(outcome), "v37") ~ "V-Spontaneous informative",
      TRUE ~ outcome
    )
  )

lm_table_exp2_usa <- lm_table_exp2_usa %>%
  mutate(Model = paste0("Model ", rep(1:5, each = 2))) %>%
  relocate(Model, .before = 1)

lm_table_exp2_usa <- lm_table_exp2_usa %>%
  mutate(df = paste0("(", df1, ", ", df2, ")")) %>%
  dplyr::select(-df1, -df2)

lm_table_exp2_usa <- lm_table_exp2_usa %>%
  mutate(CI = paste0("[", conf.low, ", ", conf.high, "]")) %>%
  dplyr::select(-conf.low, -conf.high)

lm_table_exp2_usa <- lm_table_exp2_usa %>%
  relocate(
    Model, outcome, term, estimate, CI, std.error, p.value,
    F, p_model, r2, df,
    .before = 1
  )

outcome_order <- c(
  "V-Requestive",
  "V-Expressive declarative",
  "V-Spontaneous informative",
  "V-Elicited informative",
  "V-Interrogative"
)

lm_table_exp2_usa <- lm_table_exp2_usa %>%
  mutate(outcome = factor(outcome, levels = outcome_order, ordered = TRUE)) %>%
  arrange(outcome, Model, term)

# write.xlsx(lm_table_exp2_usa, file = "lm_table_exp2_usa.xlsx", overwrite = TRUE)


# Experiment 3, Table S16: index-finger pointers vs. non-index-finger pointers ----------------------------

t.test(df_gis_usa_raw$v7_conf_res ~ df_gis_usa_raw$already_index_finger_point)
t.test(df_gis_usa_raw$v12_conf_ask ~ df_gis_usa_raw$already_index_finger_point)
t.test(df_gis_usa_raw$v30_conf_req ~ df_gis_usa_raw$already_index_finger_point) 
t.test(df_gis_usa_raw$v32_conf_dec ~ df_gis_usa_raw$already_index_finger_point) 
t.test(df_gis_usa_raw$v37_conf_pro ~ df_gis_usa_raw$already_index_finger_point) 

t.test(df_gis_ger_raw$v7_conf_res ~ df_gis_ger_raw$already_index_finger_point)
t.test(df_gis_ger_raw$v12_conf_ask ~ df_gis_ger_raw$already_index_finger_point)
t.test(df_gis_ger_raw$v30_conf_req ~ df_gis_ger_raw$already_index_finger_point) 
t.test(df_gis_ger_raw$v32_conf_dec ~ df_gis_ger_raw$already_index_finger_point) 
t.test(df_gis_ger_raw$v37_conf_pro ~ df_gis_ger_raw$already_index_finger_point) 

m1 <- lm(df_gis_usa_raw$v7_conf_res ~ df_gis_usa_raw$already_index_finger_point)
summary(m1)
m1 <- lm(df_gis_usa_raw$v12_conf_ask ~ df_gis_usa_raw$already_index_finger_point)
summary(m1)
m1 <- lm(df_gis_usa_raw$v30_conf_req ~ df_gis_usa_raw$already_index_finger_point) 
summary(m1)
m1 <- lm(df_gis_usa_raw$v32_conf_dec ~ df_gis_usa_raw$already_index_finger_point) 
summary(m1)
m1 <- lm(df_gis_usa_raw$v37_conf_pro ~ df_gis_usa_raw$already_index_finger_point) 
summary(m1)

m1 <- lm(df_gis_ger_raw$v7_conf_res ~ df_gis_ger_raw$already_index_finger_point)
summary(m1)
m1 <- lm(df_gis_ger_raw$v12_conf_ask ~ df_gis_ger_raw$already_index_finger_point)
summary(m1)
m1 <- lm(df_gis_ger_raw$v30_conf_req ~ df_gis_ger_raw$already_index_finger_point) 
summary(m1)
m1 <- lm(df_gis_ger_raw$v32_conf_dec ~ df_gis_ger_raw$already_index_finger_point) 
summary(m1)
m1 <- lm(df_gis_ger_raw$v37_conf_pro ~ df_gis_ger_raw$already_index_finger_point) 
summary(m1)

m1 <- lm(df_gis_ger_usa_raw$v7_conf_res ~ df_gis_ger_usa_raw$already_index_finger_point + df_gis_ger_usa_raw$usa)
summary(m1)
m1 <- lm(df_gis_ger_usa_raw$v12_conf_ask ~ df_gis_ger_usa_raw$already_index_finger_point + df_gis_ger_usa_raw$usa)
summary(m1)
m1 <- lm(df_gis_ger_usa_raw$v30_conf_req ~ df_gis_ger_usa_raw$already_index_finger_point + df_gis_ger_usa_raw$usa) 
summary(m1)
m1 <- lm(df_gis_ger_usa_raw$v32_conf_dec ~ df_gis_ger_usa_raw$already_index_finger_point + df_gis_ger_usa_raw$usa) 
summary(m1)
m1 <- lm(df_gis_ger_usa_raw$v37_conf_pro ~ df_gis_ger_usa_raw$already_index_finger_point + df_gis_ger_usa_raw$usa) 
summary(m1)



mods_ger_usa_point <- list(
  m_ger_usa_point_v7  = lm(v7_conf_res ~ already_index_finger_point + usa, data = df_gis_ger_usa_raw),
  m_ger_usa_point_v12 = lm(v12_conf_ask ~ already_index_finger_point + usa, data = df_gis_ger_usa_raw),
  m_ger_usa_point_v30 = lm(v30_conf_req ~ already_index_finger_point + usa, data = df_gis_ger_usa_raw),
  m_ger_usa_point_v32 = lm(v32_conf_dec ~ already_index_finger_point + usa, data = df_gis_ger_usa_raw),
  m_ger_usa_point_v37 = lm(v37_conf_pro ~ already_index_finger_point + usa, data = df_gis_ger_usa_raw)
)

# Build table: coefficient-level stats + model-level stats appended
lm_table_ger_usa_point <- imap_dfr(mods_ger_usa_point, function(m, outcome_name) {
  
  coef_tab <- broom::tidy(m, conf.int = TRUE) %>%
    mutate(
      outcome   = outcome_name,
      estimate  = round(estimate, 2),
      std.error = round(std.error, 2),
      statistic = round(statistic, 2),   # t for coefficient
      p.value   = round(p.value, 2),
      conf.low  = round(conf.low, 2),
      conf.high = round(conf.high, 2)
    )
  
  fit_tab <- broom::glance(m) %>%
    transmute(
      outcome   = outcome_name,
      N         = nobs(m),
      r2        = round(r.squared, 2),
      adj_r2    = round(adj.r.squared, 2),
      F         = round(statistic, 2),   # F for overall model
      df1       = df,
      df2       = df.residual,
      p_model   = round(p.value, 2)
    )
  
  left_join(coef_tab, fit_tab, by = "outcome")
})

lm_table_ger_usa_point <- lm_table_ger_usa_point %>%
  dplyr::filter(term %in% c("already_index_finger_point", "usa")) %>%
  dplyr::mutate(term = dplyr::recode(term,
                                     already_index_finger_point = "Group (index-finger pointing)",
                                     usa = "Cultural Cohort (American)")) %>%
  dplyr::select(outcome, term,
                estimate, std.error, statistic, p.value, conf.low, conf.high,
                F, df1, df2, p_model, r2, adj_r2, N)

lm_table_ger_usa_point <- lm_table_ger_usa_point %>%
  mutate(
    outcome = case_when(
      str_detect(str_to_lower(outcome), "v7")  ~ "V-Elicited informative",
      str_detect(str_to_lower(outcome), "v12") ~ "V-Interrogative",
      str_detect(str_to_lower(outcome), "v30") ~ "V-Requestive",
      str_detect(str_to_lower(outcome), "v32") ~ "V-Expressive declarative",
      str_detect(str_to_lower(outcome), "v37") ~ "V-Spontaneous informative",
      TRUE ~ outcome
    )
  )

lm_table_ger_usa_point <- lm_table_ger_usa_point %>%
  mutate(Model = paste0("Model ", rep(1:5, each = 2))) %>%
  relocate(Model, .before = 1)

lm_table_ger_usa_point <- lm_table_ger_usa_point %>%
  mutate(df = paste0("(", df1, ", ", df2, ")")) %>%
  dplyr::select(-df1, -df2)

lm_table_ger_usa_point <- lm_table_ger_usa_point %>%
  mutate(CI = paste0("[", conf.low, ", ", conf.high, "]")) %>%
  dplyr::select(-conf.low, -conf.high)

lm_table_ger_usa_point <- lm_table_ger_usa_point %>%
  relocate(
    Model, outcome, term, estimate, CI, std.error, p.value,
    F, p_model, r2, df,
    .before = 1
  )

outcome_order <- c(
  "V-Requestive",
  "V-Expressive declarative",
  "V-Spontaneous informative",
  "V-Elicited informative",
  "V-Interrogative"
)

lm_table_ger_usa_point <- lm_table_ger_usa_point %>%
  mutate(outcome = factor(outcome, levels = outcome_order, ordered = TRUE)) %>%
  arrange(outcome, Model, term)

# write.xlsx(lm_table_ger_usa_point, file = "lm_table_ger_usa_point.xlsx", overwrite = TRUE)


# Experiment 3: TOST index-finger pointers vs. non-index-finger pointers ----------------

# v7_conf_res
x <- df_gis_ger_usa_raw$v7_conf_res[df_gis_ger_usa_raw$already_index_finger_point == 1]  # usa
y <- df_gis_ger_usa_raw$v7_conf_res[df_gis_ger_usa_raw$already_index_finger_point == 0]  # german

TOSTER::tsum_TOST(
  m1 = mean(x), m2 = mean(y),
  sd1 = sd(x),  sd2 = sd(y),
  n1 = length(x), n2 = length(y),
  low_eqbound  = -0.50,
  high_eqbound =  0.50,
  eqbound_type = "SMD",   # <-- key for Cohen's d bounds
  alpha = 0.05,
  var.equal = FALSE
)

# v12_conf_ask
x <- df_gis_ger_usa_raw$v12_conf_ask[df_gis_ger_usa_raw$already_index_finger_point == 1]  # students
y <- df_gis_ger_usa_raw$v12_conf_ask[df_gis_ger_usa_raw$already_index_finger_point == 0]  # parents

TOSTER::tsum_TOST(
  m1 = mean(x), m2 = mean(y),
  sd1 = sd(x),  sd2 = sd(y),
  n1 = length(x), n2 = length(y),
  low_eqbound  = -0.50,
  high_eqbound =  0.50,
  eqbound_type = "SMD",   # <-- key for Cohen's d bounds
  alpha = 0.05,
  var.equal = FALSE
)

# v30_conf_req
x <- df_gis_ger_usa_raw$v30_conf_req[df_gis_ger_usa_raw$already_index_finger_point == 1]  # students
y <- df_gis_ger_usa_raw$v30_conf_req[df_gis_ger_usa_raw$already_index_finger_point == 0]  # parents

TOSTER::tsum_TOST(
  m1 = mean(x), m2 = mean(y),
  sd1 = sd(x),  sd2 = sd(y),
  n1 = length(x), n2 = length(y),
  low_eqbound  = -0.50,
  high_eqbound =  0.50,
  eqbound_type = "SMD",   # <-- key for Cohen's d bounds
  alpha = 0.05,
  var.equal = FALSE
)

# v32_conf_dec
x <- df_gis_ger_usa_raw$v32_conf_dec[df_gis_ger_usa_raw$already_index_finger_point == 1]  # students
y <- df_gis_ger_usa_raw$v32_conf_dec[df_gis_ger_usa_raw$already_index_finger_point == 0]  # parents

TOSTER::tsum_TOST(
  m1 = mean(x), m2 = mean(y),
  sd1 = sd(x),  sd2 = sd(y),
  n1 = length(x), n2 = length(y),
  low_eqbound  = -0.50,
  high_eqbound =  0.50,
  eqbound_type = "SMD",   # <-- key for Cohen's d bounds
  alpha = 0.05,
  var.equal = FALSE
)

# v37_conf_pro

x <- df_gis_ger_usa_raw$v37_conf_pro[df_gis_ger_usa_raw$already_index_finger_point == 1]  # students
y <- df_gis_ger_usa_raw$v37_conf_pro[df_gis_ger_usa_raw$already_index_finger_point == 0]  # parents

TOSTER::tsum_TOST(
  m1 = mean(x), m2 = mean(y),
  sd1 = sd(x),  sd2 = sd(y),
  n1 = length(x), n2 = length(y),
  low_eqbound  = -0.50,
  high_eqbound =  0.50,
  eqbound_type = "SMD",   # <-- key for Cohen's d bounds
  alpha = 0.05,
  var.equal = FALSE
)



# Experiment 3, Table S17: Regressions predicting confidence score, USA versus GERMAN parents ----------------------------------------------------------

m1 <- lm(df_gis_ger_usa_raw$v7_conf_res ~ df_gis_ger_usa_raw$usa + df_gis_ger_usa_raw$parent_age) 
summary(m1) #0.08~

m1 <- lm(df_gis_ger_usa_raw$v12_conf_ask ~ df_gis_ger_usa_raw$usa + df_gis_ger_usa_raw$parent_age) 
summary(m1) #0.04, usa lower

m1 <- lm(df_gis_ger_usa_raw$v30_conf_req ~ df_gis_ger_usa_raw$usa + df_gis_ger_usa_raw$parent_age) 
summary(m1) #
lm.beta(m1)

m1 <- lm(df_gis_ger_usa_raw$v32_conf_dec ~ df_gis_ger_usa_raw$usa + df_gis_ger_usa_raw$parent_age) 
summary(m1) #

m1 <- lm(df_gis_ger_usa_raw$v37_conf_pro ~ df_gis_ger_usa_raw$usa + df_gis_ger_usa_raw$parent_age) 
summary(m1) #0.003, usa lower 


mods_ger_usa <- list(
  m_ger_usa_v7  = lm(v7_conf_res ~ participant_age + usa, data = df_gis_ger_usa_raw),
  m_ger_usa_v12 = lm(v12_conf_ask ~ participant_age + usa, data = df_gis_ger_usa_raw),
  m_ger_usa_v30 = lm(v30_conf_req ~ participant_age + usa, data = df_gis_ger_usa_raw),
  m_ger_usa_v32 = lm(v32_conf_dec ~ participant_age + usa, data = df_gis_ger_usa_raw),
  m_ger_usa_v37 = lm(v37_conf_pro ~ participant_age + usa, data = df_gis_ger_usa_raw)
)

# Build table: coefficient-level stats + model-level stats appended
lm_table_ger_usa <- imap_dfr(mods_ger_usa, function(m, outcome_name) {
  
  coef_tab <- broom::tidy(m, conf.int = TRUE) %>%
    mutate(
      outcome   = outcome_name,
      estimate  = round(estimate, 2),
      std.error = round(std.error, 2),
      statistic = round(statistic, 2),   # t for coefficient
      p.value   = round(p.value, 2),
      conf.low  = round(conf.low, 2),
      conf.high = round(conf.high, 2)
    )
  
  fit_tab <- broom::glance(m) %>%
    transmute(
      outcome   = outcome_name,
      N         = nobs(m),
      r2        = round(r.squared, 2),
      adj_r2    = round(adj.r.squared, 2),
      F         = round(statistic, 2),   # F for overall model
      df1       = df,
      df2       = df.residual,
      p_model   = round(p.value, 2)
    )
  
  left_join(coef_tab, fit_tab, by = "outcome")
})

lm_table_ger_usa <- lm_table_ger_usa %>%
  dplyr::filter(term %in% c("usa", "participant_age")) %>%
  dplyr::mutate(term = dplyr::recode(term,
                                     usa = "Cultural Cohort (American)",
                                     participant_age = "Participant Age"
                                     )) %>%
  dplyr::select(outcome, term,
                estimate, std.error, statistic, p.value, conf.low, conf.high,
                F, df1, df2, p_model, r2, adj_r2, N)

lm_table_ger_usa <- lm_table_ger_usa %>%
  mutate(
    outcome = case_when(
      str_detect(str_to_lower(outcome), "v7")  ~ "V-Elicited informative",
      str_detect(str_to_lower(outcome), "v12") ~ "V-Interrogative",
      str_detect(str_to_lower(outcome), "v30") ~ "V-Requestive",
      str_detect(str_to_lower(outcome), "v32") ~ "V-Expressive declarative",
      str_detect(str_to_lower(outcome), "v37") ~ "V-Spontaneous informative",
      TRUE ~ outcome
    )
  )

lm_table_ger_usa <- lm_table_ger_usa %>%
  mutate(Model = paste0("Model ", rep(1:5, each = 2))) %>%
  relocate(Model, .before = 1)

lm_table_ger_usa <- lm_table_ger_usa %>%
  mutate(df = paste0("(", df1, ", ", df2, ")")) %>%
  dplyr::select(-df1, -df2)

lm_table_ger_usa <- lm_table_ger_usa %>%
  mutate(CI = paste0("[", conf.low, ", ", conf.high, "]")) %>%
  dplyr::select(-conf.low, -conf.high)

lm_table_ger_usa <- lm_table_ger_usa %>%
  relocate(
    Model, outcome, term, estimate, CI, std.error, p.value,
    F, p_model, r2, df,
    .before = 1
  )

outcome_order <- c(
  "V-Requestive",
  "V-Expressive declarative",
  "V-Spontaneous informative",
  "V-Elicited informative",
  "V-Interrogative"
)

lm_table_ger_usa <- lm_table_ger_usa %>%
  mutate(outcome = factor(outcome, levels = outcome_order, ordered = TRUE)) %>%
  arrange(outcome, Model, term)

# write.xlsx(lm_table_ger_usa, file = "lm_table_ger_usa.xlsx", overwrite = TRUE)



# Experiment 3: TOST USA vs. GER parents ---------------------------------------------

# v7_conf_res
x <- df_gis_ger_usa_raw$v7_conf_res[df_gis_ger_usa_raw$usa == 1]  # usa
y <- df_gis_ger_usa_raw$v7_conf_res[df_gis_ger_usa_raw$usa == 0]  # german

TOSTER::tsum_TOST(
  m1 = mean(x), m2 = mean(y),
  sd1 = sd(x),  sd2 = sd(y),
  n1 = length(x), n2 = length(y),
  low_eqbound  = -0.50,
  high_eqbound =  0.50,
  eqbound_type = "SMD",   # <-- key for Cohen's d bounds
  alpha = 0.05,
  var.equal = FALSE
)

# v12_conf_ask
x <- df_gis_ger_usa_raw$v12_conf_ask[df_gis_ger_usa_raw$usa == 1]  # students
y <- df_gis_ger_usa_raw$v12_conf_ask[df_gis_ger_usa_raw$usa == 0]  # parents

TOSTER::tsum_TOST(
  m1 = mean(x), m2 = mean(y),
  sd1 = sd(x),  sd2 = sd(y),
  n1 = length(x), n2 = length(y),
  low_eqbound  = -0.50,
  high_eqbound =  0.50,
  eqbound_type = "SMD",   # <-- key for Cohen's d bounds
  alpha = 0.05,
  var.equal = FALSE
)

# v30_conf_req
x <- df_gis_ger_usa_raw$v30_conf_req[df_gis_ger_usa_raw$usa == 1]  # students
y <- df_gis_ger_usa_raw$v30_conf_req[df_gis_ger_usa_raw$usa == 0]  # parents

TOSTER::tsum_TOST(
  m1 = mean(x), m2 = mean(y),
  sd1 = sd(x),  sd2 = sd(y),
  n1 = length(x), n2 = length(y),
  low_eqbound  = -0.50,
  high_eqbound =  0.50,
  eqbound_type = "SMD",   # <-- key for Cohen's d bounds
  alpha = 0.05,
  var.equal = FALSE
)

# v32_conf_dec
x <- df_gis_ger_usa_raw$v32_conf_dec[df_gis_ger_usa_raw$usa == 1]  # students
y <- df_gis_ger_usa_raw$v32_conf_dec[df_gis_ger_usa_raw$usa == 0]  # parents

TOSTER::tsum_TOST(
  m1 = mean(x), m2 = mean(y),
  sd1 = sd(x),  sd2 = sd(y),
  n1 = length(x), n2 = length(y),
  low_eqbound  = -0.50,
  high_eqbound =  0.50,
  eqbound_type = "SMD",   # <-- key for Cohen's d bounds
  alpha = 0.05,
  var.equal = FALSE
)

# v37_conf_pro

x <- df_gis_ger_usa_raw$v37_conf_pro[df_gis_ger_usa_raw$usa == 1]  # students
y <- df_gis_ger_usa_raw$v37_conf_pro[df_gis_ger_usa_raw$usa == 0]  # parents

TOSTER::tsum_TOST(
  m1 = mean(x), m2 = mean(y),
  sd1 = sd(x),  sd2 = sd(y),
  n1 = length(x), n2 = length(y),
  low_eqbound  = -0.50,
  high_eqbound =  0.50,
  eqbound_type = "SMD",   # <-- key for Cohen's d bounds
  alpha = 0.05,
  var.equal = FALSE
)


# Exporting datasets ------------------------------------------------------

# write.csv(df_gis_exp2_raw, 
#           file = "filepath/df_gis_exp2_raw_20260223.csv", row.names = TRUE )
# write.csv(df_gis_usa_raw, 
#           file = "filepath/df_gis_usa_raw_20260223.csv", row.names = TRUE )
# write.csv(df_gis_ger_raw, 
#           file = "filepath/df_gis_ger_raw_20260223.csv", row.names = TRUE )
# write.csv(df_gis_ger_usa_raw, 
#           file = "filepath/df_gis_ger_usa_raw_20260223.csv", row.names = TRUE )

