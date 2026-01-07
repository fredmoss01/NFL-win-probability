## Ladda upp paket

library(nflreadr)           # Paket för NFL data
library(dplyr)              # Städa och struktur
library(ggplot2)            # Rita plots och heatmaps
library(pROC)               # För utvärdering av modeller - AUC, ROC, osv.
library(car)                # För att kunna beräkna VIF
library(splines)            # För naturliga splines i i log modell








## Antal tecken och seed
options(digits = 10)
set.seed(1029)







###############
############### vilka säsonger  (train/test osv)
###############




### 4th down + FG/GO/PUNT: mer data = vi tar 2010+
all_seasons    <- 2010:2024
train_seasons  <- 2010:2022
test_seasons   <- 2023:2024



### PAT/2PT: INTE före 2015 (regeländring grejen)
pat_train_seasons <- 2015:2022
pat_test_seasons  <- 2023:2024



###############
############### Hämta playbyplay data
###############

## nflreadr::.clear_cache()  # För att refresha
p_data <- load_pbp(all_seasons)









###############
############### Skapa datatabeller för att minska storleken på data frames
############### Tar jätte lång tid annars

# Tillstånd datatabell
current_status <- p_data %>%
  transmute(
    season, season_type, week,
    game_id, play_id,
    posteam, defteam,
    posteam_home = as.integer(posteam == home_team),
    score_differential,
    yardline_100,
    down,
    ydstogo,
    game_seconds_remaining,
    
  )





###############
############### PAT/2PT beslut
###############


## PAT/2PT tabell
PAT_decision <- p_data %>%
  filter(extra_point_attempt == 1 | two_point_attempt == 1) %>%
  transmute(
    season, 
    game_id, play_id,
    score_differential,
    posteam, 
    posteam_home = as.integer(posteam == home_team),
    game_seconds_remaining,
    yardline_100,
    down, 
    ydstogo,
    qtr,
    actual_choice = case_when(
      two_point_attempt == 1 ~ "2PT",
      extra_point_attempt == 1 ~ "PAT",
      TRUE ~ NA_character_
    )
  )





###############
############### 4th down beslut
###############

## 4th down tabell

fourth_decision <- p_data %>%
  filter(down == 4) %>%
  transmute(
    season, season_type, week,
    game_id, play_id,
    posteam, defteam,
    posteam_home = as.integer(posteam == home_team),
    game_seconds_remaining,
    score_differential,
    yardline_100,
    down,
    ydstogo,
    qtr,
    play_type,
    field_goal_attempt,
    punt_attempt,
    
    # “hypotetisk”/potential fg-distans: yardline_100 + 18 (standard i NFL)
    potential_fg_dist = yardline_100 + 18,
    
    actual_choice = case_when(
      field_goal_attempt == 1                 ~ "FG",
      punt_attempt       == 1                 ~ "Punt",
      play_type          %in% c("pass","run") ~ "Go",
      TRUE ~ NA_character_
    )
  )








###############
############### 
###############
############### train/test uppdelning
###############
###############
############### 



## PAT/2PT: Från 2015
PAT_decision_train <- PAT_decision %>% filter(season %in% pat_train_seasons)
PAT_decision_test  <- PAT_decision %>% filter(season %in% pat_test_seasons)



## 4th down: Från 2010
fourth_decision_train <- fourth_decision %>% filter(season %in% train_seasons)
fourth_decision_test  <- fourth_decision %>% filter(season %in% test_seasons)




## Snabbkoll att allt stämmer
dplyr::count(PAT_decision_train)
dplyr::count(PAT_decision_test)
dplyr::count(fourth_decision_train, actual_choice)
dplyr::count(fourth_decision_test,  actual_choice)


###############
###############
############### FG-model 
###############
###############


## FG tabell
## made = 1 om den gick in, annars 0
fg_attempts_train <- p_data %>%
  filter(
    season %in% train_seasons,
    field_goal_attempt == 1,
    !is.na(yardline_100)
  ) %>%
  transmute(
    made          = as.integer(field_goal_result == "made"),
    kick_distance = yardline_100 + 18
  )




fg_attempts_test <- p_data %>%
  filter(
    season %in% test_seasons,
    field_goal_attempt == 1,
    !is.na(yardline_100)
  ) %>%
  transmute(
    made          = as.integer(field_goal_result == "made"),
    kick_distance = yardline_100 + 18
  )





## Log FG modellen
fg_glm <- glm(
  made ~ kick_distance,
  data   = fg_attempts_train,
  family = binomial()
)

###############
############### Utvärdering av fg_modell
###############



fg_attempts_test$p_hat <- predict(fg_glm, newdata = fg_attempts_test, type = "response")

rad <- !is.na(fg_attempts_test$p_hat)

y_test_1 <- fg_attempts_test$made[rad]

p_test_1 <- fg_attempts_test$p_hat[rad]



brier_test <- mean((p_test_1 - y_test_1)^2)

roc_test <- pROC::roc(response = y_test_1, predictor = p_test_1, quiet = TRUE)

auc_test     <- as.numeric(pROC::auc(roc_test))




best_grans   <- as.numeric(pROC::coords(roc_test, "best", ret = "threshold"))

pred_class <- ifelse(p_test_1 >= best_grans, 1L, 0L)

tab_test      <- table(y_test_1, pred_class)

error_rate_test <- (tab_test[1,2] + tab_test[2,1]) / length(y_test_1)



sens_test       <- sum(pred_class == 1 & y_test_1 == 1) / sum(y_test_1 == 1)

spec_test       <- sum(pred_class == 0 & y_test_1 == 0) / sum(y_test_1 == 0)




# Outputs

brier_test
auc_test
tab_test
error_rate_test 
sens_test 
spec_test

pROC::plot.roc(roc_test, print.auc = TRUE, legacy.axes = TRUE)
abline(0, 1, lty = 2, col = "grey70")








###############
############### FG-prob för “potentiella” FG på 4th downs (train + test)
###############

# Max distans så modellen inte börjar gissa på 90 yards (det blir bara dumt)
kick_max <- max(fg_attempts_train$kick_distance, na.rm = TRUE)
kick_min <- min(fg_attempts_train$kick_distance, na.rm = TRUE)




fg_max <- 70
kick_tak    <- min(kick_max, fg_max)



# train
fourth_decision_train$predict_fg <- predict(
  fg_glm,
  newdata = data.frame(
    kick_distance = pmin(pmax(fourth_decision_train$potential_fg_dist, kick_min), kick_tak)
  ),
  type = "response"
)



fourth_decision_train$predict_fg[fourth_decision_train$potential_fg_dist > kick_tak] <- 0




# test
fourth_decision_test$predict_fg <- predict(
  fg_glm,
  newdata = data.frame(
    kick_distance = pmin(pmax(fourth_decision_test$potential_fg_dist, kick_min), kick_tak)
  ),
  type = "response"
)








fourth_decision_test$predict_fg[fourth_decision_test$potential_fg_dist > kick_tak] <- 0





###############
############### regler för “in-range” FG 
###############


# p_min: under detta så är FG typ “för hopplöst” (förutom i crunch time)
prob_min    <- 0.15
t_crunch <- 20









###############
############### Kicker multipliers (train): band för distans, primary kicker per team/season
###############




## distans-intervall, typ buckets
fg_int <- c(0, 30, 40, 50, 55, 60, 65, 70, Inf)




## bygg fg_train med kicker-namn 
fg_train <- p_data %>%
  dplyr::filter(
    season %in% train_seasons,
    field_goal_attempt == 1,
    !is.na(yardline_100),
    !is.na(posteam),
    !is.na(kicker_player_name)
  ) %>%
  dplyr::transmute(
    season,
    posteam,
    kicker_player_name,
    made          = as.integer(field_goal_result == "made"),
    kick_distance = yardline_100 + 18,
    kick_int      = cut(kick_distance, breaks = fg_int, right = FALSE, include.lowest = TRUE)
  )





## primary kicker = den som sparkade mest per lag & säsong (lite “good enough”)
prim_kicker <- fg_train %>%
  dplyr::count(season, posteam, kicker_player_name, name = "att") %>%
  dplyr::arrange(season, posteam, dplyr::desc(att)) %>%
  dplyr::group_by(season, posteam) %>%
  dplyr::slice(1) %>%
  dplyr::ungroup() %>%
  dplyr::select(season, posteam, kicker_player_name)






## nedre gräns så att odds inte råkar blir 0
EPS <- 1e-6
N_MIN_KICKER_BAND <- 10



## liga snitt per intervall
nfl_int <- fg_train %>%
  dplyr::group_by(kick_int) %>%
  dplyr::summarise(
    x = sum(made, na.rm = TRUE),
    n = dplyr::n(),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    p_nfl = dplyr::if_else(n > 0, x / n, NA_real_),
    p_nfl = pmin(pmax(p_nfl, EPS), 1 - EPS),
    odds_nfl = p_nfl / (1 - p_nfl)
  ) %>%
  dplyr::select(kick_int, p_nfl, odds_nfl, n)





## kicker-snitt per intervall
kicker_int <- fg_train %>%
  dplyr::group_by(kicker_player_name, kick_int) %>%
  dplyr::summarise(
    x = sum(made, na.rm = TRUE),
    n = dplyr::n(),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    p_kicker = dplyr::if_else(n >= N_MIN_KICKER_BAND, x / n, NA_real_),
    p_kicker = pmin(pmax(p_kicker, EPS), 1 - EPS),
    odds_kicker = p_kicker / (1 - p_kicker)
  ) %>%
  dplyr::select(kicker_player_name, kick_int, p_kicker, odds_kicker, n)





## team-season-intervall faktor (max tak så att det inte blir konstigt som innan)
kicker_x_team_int <- prim_kicker %>%
  dplyr::left_join(kicker_int, by = "kicker_player_name") %>%
  dplyr::left_join(nfl_int, by = "kick_int", suffix = c("_kicker","_nfl")) %>%
  dplyr::mutate(
    raw_k = dplyr::if_else(
      is.na(odds_kicker) | is.na(odds_nfl) | !is.finite(odds_kicker) | !is.finite(odds_nfl),
      1.0,
      odds_kicker / odds_nfl
    ),
    faktor = pmin(pmax(raw_k, 0.5), 2.0)
  ) %>%
  dplyr::select(season, posteam, kick_int, faktor, kicker_player_name)








###############
############### WP-modell (gissa WP givet tillstånd)
###############





## matchvinnare per game_id 
schedule <- nflreadr::load_schedules(seasons = all_seasons)

match_winner <- schedule %>%
  dplyr::transmute(
    game_id,
    winner = dplyr::case_when(
      home_score > away_score ~ home_team,
      away_score > home_score ~ away_team,
      TRUE ~ NA_character_
    )
  )




## train/test för WP


state_train <- current_status %>%
  dplyr::filter(season %in% train_seasons) %>%
  dplyr::left_join(match_winner, by ="game_id") %>%
  dplyr::mutate(posteam_won = as.integer(posteam == winner)) %>%
  dplyr::filter(!is.na(posteam_won))



state_test <- current_status %>%
  dplyr::filter(season %in% test_seasons) %>%
  dplyr::left_join(match_winner, by = "game_id") %>%
  dplyr::mutate(posteam_won = as.integer(posteam == winner)) %>%
  dplyr::filter(!is.na(posteam_won))








## WP-modellen
wp_glm <- glm(
  posteam_won ~
    yardline_100 +
    down +
    ydstogo +
    score_differential * splines::ns(game_seconds_remaining, df = 4),
  data = state_train,
  family = binomial()
)








###############
############### Utvärdering av WP modell
###############



state_test$p_hat_wp <- predict(wp_glm, newdata = state_test, type = "response")

ok_wp <- !is.na(state_test$p_hat_wp)

y_wp  <- state_test$posteam_won[ok_wp]

p_wp  <- state_test$p_hat_wp[ok_wp]

brier_wp <- mean((p_wp - y_wp)^2)

roc_obj_wp <- pROC::roc(response = y_wp, predictor = p_wp, quiet = TRUE)

auc_wp     <- as.numeric(pROC::auc(roc_obj_wp))



best_thr_wp   <- as.numeric(pROC::coords(roc_obj_wp, "best", ret = "threshold"))


pred_class_wp <- ifelse(p_wp >= best_thr_wp, 1L, 0L)


tab_wp        <- table(y_wp, pred_class_wp)

error_rate_wp <- (tab_wp[1,2] + tab_wp[2,1]) / length(y_wp)

sens_wp       <- sum(pred_class_wp == 1 & y_wp == 1) / sum(y_wp == 1)

spec_wp       <- sum(pred_class_wp == 0 & y_wp == 0) / sum(y_wp == 0)



#Outputs

brier_wp
auc_wp
tab_wp
error_rate_wp; sens_wp; spec_wp
vif(wp_glm)

pROC::plot.roc(roc_obj_wp, print.auc = TRUE, legacy.axes = TRUE)
abline(0, 1, lty = 2, col = "grey70")




###############
############### wp_now på decision-tabellerna (baseline innan man räknar EWP efter beslut)
###############

PAT_decision_train <- PAT_decision_train %>%
  dplyr::mutate(wp_now = predict(wp_glm, newdata = ., type ="response"))



PAT_decision_test <- PAT_decision_test %>%
  dplyr::mutate(wp_now = predict(wp_glm, newdata = ., type ="response"))




fourth_decision_train <- fourth_decision_train %>%
  dplyr::mutate(wp_now = predict(wp_glm, newdata = ., type ="response"))


fourth_decision_test <- fourth_decision_test %>%
  dplyr::mutate(wp_now = predict(wp_glm, newdata = ., type ="response"))






###############
############### justerad FG-sannolikhet med kicker-faktor
###############

fourth_decision_train <- fourth_decision_train %>%
  dplyr::mutate(
    kick_int = cut(potential_fg_dist, breaks = fg_int, right = FALSE, include.lowest = TRUE)
  ) %>%
  dplyr::left_join(kicker_x_team_int, by = c("season", "posteam", "kick_int")) %>%
  dplyr::mutate(
    faktor      = dplyr::coalesce(faktor, 1.0),
    p_fg        = pmin(predict_fg, 1 - 1e-6),   # behåll 0 exakt, men undvik 1.0
    odds_fg     = p_fg / (1 - p_fg),
    odds_fg_adj = odds_fg * faktor,
    predict_fg_adj = odds_fg_adj / (1 + odds_fg_adj)
  ) %>%
  dplyr::select(-p_fg)




fourth_decision_test <- fourth_decision_test %>%
  dplyr::mutate(
    kick_int = cut(potential_fg_dist, breaks = fg_int, right = FALSE, include.lowest = TRUE)
  ) %>%
  dplyr::left_join(kicker_x_team_int, by = c("season", "posteam", "kick_int")) %>%
  dplyr::mutate(
    faktor      = dplyr::coalesce(faktor, 1.0),
    p_fg        = pmin(predict_fg, 1 - 1e-6),
    odds_fg     = p_fg / (1 - p_fg),
    odds_fg_adj = odds_fg * faktor,
    predict_fg_adj = odds_fg_adj / (1 + odds_fg_adj)
  ) %>%
  dplyr::select(-p_fg)


###############################################################################
##########################      NEXT      #####################################
###############################################################################














###############
############### A1) 4th down GO success – bin-modell (TRAIN)
###############


go_cut_y <- function(y) {
  # yardline_100 kan bli 100 ibland, så sätter tak på det för lite så cut inte blir NA
  y2 <- pmin(pmax(y, 0), 99.999)
  cut(y2, breaks = seq(0,100,by=10), right = FALSE, include.lowest = TRUE)
}




go_cut_togo <- function(x) {
  # sista break måste vara Inf när right=FALSE, annars NA
  x2 <- pmax(x, 0)
  cut(x2, breaks = c(0,1,2,3,5,7,10,20,Inf), right = FALSE, include.lowest = TRUE)
}



go_train <- p_data %>%
  dplyr::filter(
    season %in% train_seasons,
    down == 4,
    play_type %in% c("pass","run"),
    !is.na(ydstogo),
    !is.na(yardline_100)
  ) %>%
  dplyr::mutate(
    yard_bin = go_cut_y(yardline_100),
    togo_bin = go_cut_togo(ydstogo),
    
    # “success” = fick ny first down eller TD eller bara att yards_gained räckte
    success  = as.integer(
      (first_down == 1) |
        (touchdown == 1) |
        (yards_gained >= ydstogo)
    )
  )




N_MIN_GO_CELL <- 20  # minimigräns för hur många “Go”-försök för given bin/cell

go_rate_table <- go_train %>%
  dplyr::group_by(yard_bin, togo_bin) %>%
  dplyr::summarise(
    x = sum(success, na.rm = TRUE),
    n = dplyr::n(),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    p_go = dplyr::if_else(n >= N_MIN_GO_CELL, x / n, NA_real_)
  ) %>%
  dplyr::select(yard_bin, togo_bin, p_go)





# ifall om det blir en “tom” cell
p_go_overall <- mean(go_train$success, na.rm = TRUE)





# lägg på prediktion på 4th decision-tabellerna (train/test)
fourth_decision_train <- fourth_decision_train %>%
  dplyr::mutate(
    yard_bin = go_cut_y(yardline_100),
    togo_bin = go_cut_togo(ydstogo)
  ) %>%
  dplyr::left_join(go_rate_table, by = c("yard_bin","togo_bin")) %>%
  dplyr::mutate(
    predict_go_convert = dplyr::coalesce(p_go, p_go_overall)
  ) %>%
  dplyr::select(-p_go)



fourth_decision_test <- fourth_decision_test %>%
  dplyr::mutate(
    yard_bin = go_cut_y(yardline_100),
    togo_bin = go_cut_togo(ydstogo)
  ) %>%
  dplyr::left_join(go_rate_table, by = c("yard_bin","togo_bin")) %>%
  dplyr::mutate(
    predict_go_convert = dplyr::coalesce(p_go, p_go_overall)
  ) %>%
  dplyr::select(-p_go)





###############
############### B) Punt (LOESS) — modell för motståndarens kontrafaktiska start efter punt
###############

## från y_pre (din yardline_100), var hamnar motståndaren i snitt efter punt?
## Skapa träningstabell för punt.
## Givet att ett lag befinner sig vid en viss yardlinje, vart kommer motståndarelaget få starta om man väljer punt




punt_train <- p_data %>%
  dplyr::filter(
    season %in% train_seasons,
    punt_attempt == 1,
    !is.na(yardline_100)
  ) %>%
  dplyr::transmute(
    y_pre     = yardline_100,
    touchback = dplyr::coalesce(touchback, 0),
    kd        = dplyr::coalesce(kick_distance, 0),
    ry        = dplyr::coalesce(return_yards, 0),
    
    # “net” blir lite special med touchback
    net       = dplyr::if_else(touchback == 1, y_pre - 20, kd - ry),
    net       = pmax(pmin(net, y_pre), -50),
    
    # vart startar opponent (yardline_100 för mottagande lag)
    opp_start = 100 - (y_pre - net),
    opp_start = pmax(pmin(opp_start, 99), 1)
  )



###### Träne LOESS modell
######
######
## Map y_pre till opp_start -> koppling melan position där bollen puntas ifrån till motståndaren får starta
## LOESS används för att skapa en mjuk prediktion då det finns olika utfal beroend vart man befinner sig på plan
## Alltså, skapa stabill punt predikt


loess_punt <- stats::loess(
  opp_start ~ y_pre,
  data   = punt_train,
  span   = 0.4,
  degree = 1
)



y_min_punt <- min(punt_train$y_pre, na.rm = TRUE)

y_max_punt <- max(punt_train$y_pre, na.rm = TRUE)




predict_punt_start <- function(y) {
  y2 <- pmax(pmin(y, y_max_punt), y_min_punt)  # klampa så loess inte blir NA
  as.numeric(stats::predict(loess_punt, newdata = data.frame(y_pre = y2)))
}



## Koppla modell till 4th down tabel och skapa backup ifall det blir NA



# lägg på prediktion direkt i 4th-tabellerna
fourth_decision_train$punt_opp_start_yardline_100 <- predict_punt_start(fourth_decision_train$yardline_100)

fourth_decision_test$punt_opp_start_yardline_100  <- predict_punt_start(fourth_decision_test$yardline_100)



# ful fallback: “typisk net 42y” (bara om nåt ändå blir NA)
fallback_punt <- function(y) {
  pmax(pmin(100 - (y - 42), 99), 1)
}


## Räddningsprocedur
## Detta görs för att säkerställa att det alltid spottas ut ett värde
## Detta för att undvika att för EWP beslut senare att det inte sker någon crash eller liknande pga NA


fourth_decision_train$punt_opp_start_yardline_100 <- dplyr::coalesce(
  fourth_decision_train$punt_opp_start_yardline_100,
  fallback_punt(fourth_decision_train$yardline_100)
)



fourth_decision_test$punt_opp_start_yardline_100 <- dplyr::coalesce(
  fourth_decision_test$punt_opp_start_yardline_100,
  fallback_punt(fourth_decision_test$yardline_100)
)


## Säkerställ att det inte råkar finns ett värde för yardlinje där lag i teorin befinner sig i målområde
## Yardlinje värde 0 eller 100 kan egentligen inte uppstå, då ska bollen ligga i målområdet och detta kan inte hända i am.fotboll.


# extra safety: alltid inom [1,99]
fourth_decision_train$punt_opp_start_yardline_100 <- pmax(pmin(fourth_decision_train$punt_opp_start_yardline_100, 99), 1)

fourth_decision_test$punt_opp_start_yardline_100  <- pmax(pmin(fourth_decision_test$punt_opp_start_yardline_100,  99), 1)









###############
############### C) PAT och 2PT (bara ligasnitt på train)
###############

## Två train tabeller för PAT och 2PT
## Skapar även predict_pat_kick och predict_2pt för att använda i EWP för PAT och EWP för 2PT


pat_kick_train <- p_data %>%
  dplyr::filter(
    season %in% pat_train_seasons,
    extra_point_attempt == 1
  ) %>%
  dplyr::transmute(pat_good = as.integer(extra_point_result == "good"))





predict_pat_kick <- mean(pat_kick_train$pat_good, na.rm = TRUE)



two_pt_train <- p_data %>%
  dplyr::filter(
    season %in% pat_train_seasons,
    two_point_attempt == 1
  ) %>%
  dplyr::transmute(two_pt_good = as.integer(two_point_conv_result == "success"))




predict_2pt <- mean(two_pt_train$two_pt_good, na.rm = TRUE)

###############
############### Part 4: Efter-tillstånd, EWP, beslut, Regret
###############

# Tid som rinner för givet beslut

TRY_TIME     <- 0
FG_TIME      <- 5
KICKOFF_TIME <- 0
PUNT_TIME    <- 6
GO_TIME      <- 6

punt_cutoff <- 30  # Regel: Inga punts innanför motståndares 30 yardlinje

# välj FG-prob (lagjusterad om den finns, annars ligasnitt)
fg_prob_vec <- function(df) dplyr::coalesce(df$predict_fg_adj, df$predict_fg)






###############
############### TRY utvärdering (PAT vs 2PT)
###############


## 1. Bygg gemensam efter-tillstånd - Efter varje extra poäng händer alltid samma sak, bollen förväntas gå över tillmotståndaren
## 2. Skapa 3 olika poäng scenario och invertera WP på rätt sätt
## 3. ta fram WP för PAT och 2PT + skapa skydd mot längd 1 bug.
## 4. Beräkna EWP, modells beslut och regret


run_try_eval <- function(df_try, wp_model, p_pat, p_2pt) {
  n <- nrow(df_try)
  
  TRY_TIME_LOCAL <- if (exists("TRY_TIME", inherits = TRUE)) get("TRY_TIME", inherits = TRUE) else 0
  KICKOFF_TIME_LOCAL <- if (exists("KICKOFF_TIME", inherits = TRUE)) get("KICKOFF_TIME", inherits = TRUE) else 0
  
  
  
  
  after_base <- df_try %>%
    dplyr::transmute(
      score_differential         = NA_real_,  # sätts per scenario direkt under
      game_seconds_remaining     = pmax(dplyr::coalesce(game_seconds_remaining, 0) - (TRY_TIME_LOCAL + KICKOFF_TIME_LOCAL), 0),
      yardline_100               = 75,
      down                       = 1,
      ydstogo                    = 10,
      
      

      posteam_home               = dplyr::coalesce(1 - posteam_home, 0)
    )
  
  
  
  ## Skapa basmall för vad som händer efter en TD beroende på success/fail så att WP modell får rätt input
  
  
  ## score_differential i try-playen är från laget som gjorde TDs perspektiv
  sd <- dplyr::coalesce(df_try$score_differential, 0)
  
  ## Matar WP med opponent som posteam => score diff måste vara från motståndarens perspektiv
  sd_opp_miss <- -(sd + 0)
  
  sd_opp_pat  <- -(sd + 1)
  
  sd_opp_2pt  <- -(sd + 2)
  
  
  
  
  pred_orig_wp <- function(sd_opp_vec) {
    nd <- after_base
    nd$score_differential <- sd_opp_vec
    wp_opp <- as.numeric(predict(wp_model, newdata = nd, type = "response"))
    1 - wp_opp
  }
  
  
  ###### WP karta för varje extrapoängsförsök och varje utfall 
  ######
  ###### 
  
  wp_pat_good <- pred_orig_wp(sd_opp_pat)
  wp_pat_miss <- pred_orig_wp(sd_opp_miss)
  
  wp_2pt_good <- pred_orig_wp(sd_opp_2pt)
  wp_2pt_fail <- pred_orig_wp(sd_opp_miss)
  
  
  
  
  ## Policy utvärdering.  Regret Del
  
  
  EWP_PAT <- p_pat * wp_pat_good + (1 - p_pat) * wp_pat_miss
  EWP_2PT <- p_2pt * wp_2pt_good + (1 - p_2pt) * wp_2pt_fail
  
  model_choice <- ifelse(EWP_2PT > EWP_PAT, "2PT", "PAT")
  maxEWP <- pmax(EWP_PAT, EWP_2PT)
  
  EWP_actual <- dplyr::case_when(
    df_try$actual_choice == "PAT" ~ EWP_PAT,
    df_try$actual_choice == "2PT" ~ EWP_2PT,
    TRUE ~ NA_real_
  )
  
  regret <- maxEWP - EWP_actual
  
  df_try %>%
    dplyr::mutate(
      EWP_PAT = EWP_PAT,
      EWP_2PT = EWP_2PT,
      model_choice = model_choice,
      regret = regret
    )
}

###############
############### 4th down utvärdering (FG/Punt/Go): EWP, begräsningar, regret
###############


## Funktion för att utvärdera 4th down beslut
## 1. Ta fram sannolikhet
## 2. Bygg eftertillstånd
## 3. Kör WP-modell på varje efter-tillstånd
## 4. Beräkna EWP för varje beslut
## 5. Applicera reglerna
## 6. Vad är modellens rekommendation och beräkna regret
## 7. Returnera den ursprungliag tabellen med EWP_FG, EWP_Punt, EWP_go, fg_allowed, punt_allowed, model_choice, maxEWP_allowed, regret




run_4th_eval2 <- function(df_fourth, wp_model,
                          prob_min       = 0.15,
                          t_crunch    = 20,
                          punt_cutoff = 30,
                          kick_tak    = 70) {
  
  fg_prob <- fg_prob_vec(df_fourth)
  
  FG_TIME <- 5; PUNT_TIME <- 6; GO_TIME <- 6; KICKOFF_TIME <- 0
  HOLD_DEPTH <- 8  # LOS -> spot vid FG-miss
  
  
  
  
  
  
  # bygg tillstånd på ett konsekvent sätt (flip possession / score / home)
  make_state <- function(df, flip_possession, add_points_for_original,
                         new_yardline_100, time_elapsed, new_down = 1, new_ydstogo = NULL) {
    
    sd_after_orig <- df$score_differential + add_points_for_original
    
    sd_after_new  <- if (flip_possession) -sd_after_orig else sd_after_orig
    

    
    home_after <- if (flip_possession) (1 - df$posteam_home) else df$posteam_home
    
    if (is.null(new_ydstogo)) new_ydstogo <- pmin(10, new_yardline_100)
    
    
    
    
    data.frame(
      score_differential         = sd_after_new,
      game_seconds_remaining     = pmax(df$game_seconds_remaining - time_elapsed, 0),
      yardline_100               = pmax(pmin(new_yardline_100, 99), 1),
      down = new_down,
      ydstogo = new_ydstogo,

      posteam_home = home_after
    )
  }
  
  # Efter-tillstånd för varje beslut/utfall
  
  st_FGmake <- make_state(df_fourth, TRUE,  3, 75, FG_TIME + KICKOFF_TIME, 1)
  
  st_FGmiss <- make_state(df_fourth, TRUE,  0, 100 - (df_fourth$yardline_100 + HOLD_DEPTH), FG_TIME, 1)
  
  st_Punt   <- make_state(df_fourth, TRUE,  0, df_fourth$punt_opp_start_yardline_100, PUNT_TIME, 1)
  
  st_GoConv <- make_state(df_fourth, FALSE, 0, pmax(df_fourth$yardline_100 - df_fourth$ydstogo, 1), GO_TIME, 1)
  
  st_GoFail <- make_state(df_fourth, TRUE,  0, 100 - df_fourth$yardline_100, GO_TIME, 1)
  
  
  
  
  
  
  # wp_model ger WP för “posteam” i state-tabellen:
  # när motståndaren är posteam => original WP = 1 - wp_opp
  
  wp_opp_fg_make  <- as.numeric(predict(wp_model, newdata = st_FGmake, type = "response"))
  
  wp_opp_fg_miss  <- as.numeric(predict(wp_model, newdata = st_FGmiss, type = "response"))
  
  wp_opp_punt     <- as.numeric(predict(wp_model, newdata = st_Punt,   type = "response"))
  
  wp_orig_go_conv <- as.numeric(predict(wp_model, newdata = st_GoConv, type = "response"))
  
  wp_opp_go_fail  <- as.numeric(predict(wp_model, newdata = st_GoFail, type = "response"))
  
  
  
  
  
  
  
  
  wp_fg_make <- 1 - wp_opp_fg_make
  
  wp_fg_miss <- 1 - wp_opp_fg_miss
  
  wp_punt    <- 1 - wp_opp_punt
  
  wp_go_conv <- wp_orig_go_conv
  
  wp_go_fail <- 1 - wp_opp_go_fail
  
  EWP_FG   <- fg_prob * wp_fg_make + (1 - fg_prob) * wp_fg_miss
  
  EWP_Punt <- wp_punt
  
  EWP_Go   <- df_fourth$predict_go_convert * wp_go_conv +
    (1 - df_fourth$predict_go_convert) * wp_go_fail
  
  # Begränsningar
  fg_possible <- df_fourth$potential_fg_dist <= kick_tak
  
  fg_allowed  <- fg_possible & ((fg_prob >= prob_min) | (df_fourth$game_seconds_remaining <= t_crunch))
  
  punt_allowed <- (df_fourth$yardline_100 > punt_cutoff)
  
  choice_mat <- cbind(
    FG   = ifelse(fg_allowed,   EWP_FG,   -Inf),
    Punt = ifelse(punt_allowed, EWP_Punt, -Inf),
    Go   = EWP_Go
  )
  
  
  
  
  idx <- max.col(choice_mat, ties.method = "first")
  
  model_choice <- colnames(choice_mat)[idx]
  
  maxEWP_allowed <- choice_mat[cbind(seq_len(nrow(choice_mat)), idx)]
  
  
  
  
  
  EWP_actual <- dplyr::case_when(
    df_fourth$actual_choice == "FG"   ~ EWP_FG,
    df_fourth$actual_choice == "Punt" ~ EWP_Punt,
    df_fourth$actual_choice == "Go"   ~ EWP_Go,
    TRUE ~ NA_real_
  )
  
  
  
  
  
  regret <- ifelse(
    is.finite(maxEWP_allowed) & !is.na(EWP_actual),
    pmax(maxEWP_allowed - EWP_actual, 0),
    NA_real_
  )
  
  
  
  
  
  dplyr::mutate(
    df_fourth,
    EWP_FG = EWP_FG,
    EWP_Punt = EWP_Punt,
    EWP_Go = EWP_Go,
    fg_allowed = fg_allowed,
    punt_allowed = punt_allowed,
    model_choice = model_choice,
    maxEWP_allowed = maxEWP_allowed,
    regret = regret
  )
}







###############
############### ta bort NA
###############

fourth_decision_train <- fourth_decision_train %>%
  dplyr::filter(
    !is.na(ydstogo),
    !is.na(yardline_100),
    !is.na(score_differential),
    !is.na(game_seconds_remaining),
    !is.na(punt_opp_start_yardline_100),
    !is.na(predict_go_convert)
  )

fourth_decision_test <- fourth_decision_test %>%
  dplyr::filter(
    !is.na(ydstogo),
    !is.na(yardline_100),
    !is.na(score_differential),
    !is.na(game_seconds_remaining),
    !is.na(punt_opp_start_yardline_100),
    !is.na(predict_go_convert)
  )






###############
############### kör utvärderingen (4th + try)
###############





fourth_decision_train <- run_4th_eval2(
  fourth_decision_train, wp_glm,
  prob_min = 0.15, t_crunch = 20, punt_cutoff = 30, kick_tak = kick_tak
)
fourth_decision_test  <- run_4th_eval2(
  fourth_decision_test,  wp_glm,
  prob_min = 0.15, t_crunch = 20, punt_cutoff = 30, kick_tak = kick_tak
)

PAT_decision_train <- run_try_eval(PAT_decision_train, wp_glm, p_pat = predict_pat_kick, p_2pt = predict_2pt)
PAT_decision_test  <- run_try_eval(PAT_decision_test,  wp_glm, p_pat = predict_pat_kick, p_2pt = predict_2pt)



###############
###############
###############
###############
###############
###############
###############
###############
###############
###############
###############      Resultat
###############
###############
###############
###############
###############
###############
###############
###############
###############
###############
###############
###############
###############
###############
###############






###############
############### OUTPUTS för FF1–FF3 (TEST = 2023–2024)
###############

## Gruppera i rutor och få beslutsregler per tillstånd 





cut_time <- function(s) {
  s_2 <- pmin(pmax(s, 0), 3600)
  cut(s_2, breaks = c(0,300,900,3601), right = FALSE, include.lowest = TRUE)
}

cut_y <- function(y) {
  # se till att det inte blir några 100 värden
  y_2 <- pmin(pmax(y, 0), 99.999)
  cut(y_2, breaks = c(0,25,50,75,100), right = FALSE, include.lowest = TRUE)
}

cut_togo <- function(x) {
  x_2 <- pmax(x, 0)
  cut(x_2, breaks = c(0,3,7,10,Inf), right = FALSE, include.lowest = TRUE)
}

cut_score <- function(sd) {
  cut(sd, breaks = c(-Inf,-14,-7,-3,0,3,7,14,Inf), right = FALSE, include.lowest = TRUE)
}



###############
############### FF1 Policy
###############

# här görs en policy-tabell som säger:
# i varje ruta (yard/togo/time/score) – vad väljer modellen oftast? + mean regret
# så man kan säga “här vill modellen typ punt” osv



ff1_fourth_policy_state <- fourth_decision_test %>%
  mutate(
    yard_bin  = cut_y(yardline_100),
    togo_bin  = cut_togo(ydstogo),
    time_bin  = cut_time(game_seconds_remaining),
    score_bin = cut_score(score_differential)
  ) %>%
  group_by(yard_bin, togo_bin, time_bin, score_bin) %>%
  summarise(
    n = n(),
    top_choice = names(sort(table(model_choice), decreasing = TRUE))[1],
    mean_regret = mean(regret, na.rm = TRUE),
    .groups = "drop"
  )






ff1_pat_policy_state <- PAT_decision_test %>%
  mutate(
    time_bin  = cut_time(game_seconds_remaining),
    score_bin = cut_score(score_differential),
    delta_EWP = EWP_2PT - EWP_PAT
  ) %>%
  group_by(score_bin, time_bin) %>%
  summarise(
    n = n(),
    top_choice = names(sort(table(model_choice), decreasing = TRUE))[1],
    mean_regret = mean(regret, na.rm = TRUE),
    mean_delta_EWP = mean(delta_EWP, na.rm = TRUE),
    .groups = "drop"
  )










###############
############### FF2: WP-modellens kvalitet (TEST) – Brier + kalibrering
###############


# WP-pred i test, brier och calibration deciles



state_test_evaluation <- current_status %>%
  filter(season %in% test_seasons) %>%
  left_join(match_winner, by="game_id") %>%
  mutate(posteam_won = as.integer(posteam == winner)) %>%
  filter(!is.na(posteam_won)) %>%
  mutate(
    wp_pred = as.numeric(predict(wp_glm, newdata = ., type = "response")),
    wp_decil = dplyr::ntile(wp_pred, 10)
  )



ff2_wp_overall <- state_test_evaluation %>%
  summarise(
    n = n(),
    brier = mean((wp_pred - posteam_won)^2, na.rm = TRUE)
  )





ff2_wp_calibration <- state_test_evaluation %>%
  group_by(wp_decil) %>%
  summarise(
    n = n(),
    pred_mean = mean(wp_pred, na.rm = TRUE),
    emp_win   = mean(posteam_won, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(wp_decil)



###############
############### FF3: Disagree + Regret (TEST) – overall + buckets
###############




###############
############### FF2 – 3 HEATMAPS (TEST 2023–2024) 
###############



###############
############### (A) BINS (score/yard/togo)
###############

ff1_cut_score <- function(sd) {
  dplyr::case_when(
    sd <= -9                    ~ "(-Inf,-9]",
    sd >= -8 & sd <= -4         ~ "[-8,-4]",
    sd >= -3 & sd <= -1         ~ "[-3,-1]",
    sd >=  0                    ~ "[0,Inf)",
    TRUE                        ~ NA_character_
  )
}







ff1_cut_yard <- function(y100) {
  y <- pmin(pmax(y100, 0), 99.999)
  cut(
    y,
    breaks = c(0,25,45,65,100),
    right = FALSE,
    include.lowest = TRUE,
    labels = c("[0-25]","[25-45]","[45-65]","[65-100]")
  )
}







ff1_cut_togo <- function(togo) {
  x <- pmax(togo, 1)
  dplyr::case_when(
    x >= 1  & x <= 2   ~ "[1-2]",
    x >= 3  & x <= 6   ~ "[3-6]",
    x >= 7  & x <= 10  ~ "[7-10]",
    x >= 11             ~ "[10+]",
    TRUE                ~ NA_character_
  )
}

score_levels <- c("(-Inf,-9]","[-8,-4]","[-3,-1]","[0,Inf)")
yard_levels  <- c("[0-25]","[25-45]","[45-65]","[65-100]")
togo_levels  <- c("[1-2]","[3-6]","[7-10]","[10+]")


###############
############### (B) cell-tabell
###############





build_ff1_cells <- function(df, time_mode = c("Q1Q3_vs_Q4", "to_4min_vs_last4min", "whole_game")) {
  time_mode <- match.arg(time_mode)
  
  df %>%
    dplyr::filter(
      !is.na(model_choice),
      !is.na(regret),
      !is.na(yardline_100),
      !is.na(ydstogo),
      !is.na(score_differential),
      !is.na(game_seconds_remaining),
      !is.na(qtr)
    ) %>%
    dplyr::filter(qtr %in% 1:4) %>%
    dplyr::mutate(
      score_bin = ff1_cut_score(score_differential),
      yard_bin  = ff1_cut_yard(yardline_100),
      togo_bin  = ff1_cut_togo(ydstogo),
      
      time_bin = dplyr::case_when(
        time_mode == "Q1Q3_vs_Q4" ~ dplyr::if_else(qtr == 4, "Q4", "Q1–Q3"),
        
        time_mode == "to_4min_vs_last4min" ~ dplyr::if_else(
          (qtr == 4) & (game_seconds_remaining <= 240),
          "Sista 4:00 (4Q)",
          "Q1 → 4Q (>4:00 kvar)"
        ),
        
        time_mode == "whole_game" ~ "Hela matchen",
        TRUE ~ NA_character_
      )
    ) %>%
    dplyr::filter(!is.na(score_bin), !is.na(yard_bin), !is.na(togo_bin), !is.na(time_bin)) %>%
    dplyr::mutate(
      score_bin = factor(score_bin, levels = score_levels),
      yard_bin  = factor(as.character(yard_bin), levels = yard_levels),
      togo_bin  = factor(togo_bin, levels = togo_levels)
    ) %>%
    dplyr::group_by(score_bin, time_bin, yard_bin, togo_bin) %>%
    dplyr::summarise(
      n = dplyr::n(),
      top_choice  = names(sort(table(model_choice), decreasing = TRUE))[1],
      mean_regret = mean(regret, na.rm = TRUE),
      .groups = "drop"
    )
}


###############
############### (C) plot-funktion
###############




plot_ff1_heatmap <- function(cell_df, title_text, subtitle_text, time_levels) {
  cell_df <- cell_df %>% dplyr::mutate(time_bin = factor(time_bin, levels = time_levels))
 
  
  
  
  
  
  
   
  ggplot(cell_df, aes(x = yard_bin, y = togo_bin, fill = mean_regret)) +
    geom_tile(color = "white", linewidth = 0.6) +
    geom_text(aes(label = top_choice), fontface = "bold", size = 4, color = "white") +
    facet_grid(score_bin ~ time_bin) +
    scale_fill_gradient(low = "lightblue", high = "darkblue") +
    labs(
      title = title_text,
      subtitle = subtitle_text,
      x = "yardlinje",
      y = "yards_to_go",
      fill = "Mean regret"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid = element_blank(),
      axis.text.x = element_text(size = 11),
      axis.text.y = element_text(size = 11),
      strip.text = element_text(face = "bold"),
      plot.title = element_text(face = "bold")
    )
}


###############
############### (D) 3 heatmaps
###############

ff1_cells_1 <- build_ff1_cells(fourth_decision_test, time_mode = "Q1Q3_vs_Q4")
p1 <- plot_ff1_heatmap(
  ff1_cells_1,
  title_text = "FF1: 4th down policy heatmap (TEST 2023–2024) – Q1–Q3 vs Q4",
  subtitle_text = "Text = vanligaste modellval per ruta; färg = mean regret",
  time_levels = c("Q1–Q3","Q4")
)
print(p1)










ff1_cells_2 <- build_ff1_cells(fourth_decision_test, time_mode = "to_4min_vs_last4min")
p2 <- plot_ff1_heatmap(
  ff1_cells_2,
  title_text = "FF1: 4th down policy heatmap (TEST 2023–2024) – till 4:00 kvar vs sista 4:00",
  subtitle_text = "Text = vanligaste modellval per ruta; färg = mean regret",
  time_levels = c("Q1 → 4Q (>4:00 kvar)","Sista 4:00 (4Q)")
)
print(p2)




ff1_cells_3 <- build_ff1_cells(fourth_decision_test, time_mode = "whole_game")
p3 <- plot_ff1_heatmap(
  ff1_cells_3,
  title_text = "ff1: 4th down policy heatmap (TEST 2023–2024) – hela matchen",
  subtitle_text = "Text = vanligaste modellval per ruta; färg = mean regret",
  time_levels = c("Hela matchen")
)
print(p3)



###############
############### FF1 – PAT/2PT HEATMAP (TEST 2023–2024)
###############

# samma idé fast för try:
# x = tid-bin (2), y = score diff (-16..16), text = top_choice, färg = regret


ff1_pat_cut_time <- function(sec) {
  s <- pmin(pmax(sec, 0), 3600)
  dplyr::if_else(
    s > 450,
    "Q1 → mitten av 4Q",
    "Sista halvan av 4Q"
  )
}

score_levels <- -16:16
score_labels <- paste0("[", score_levels, "]")

ff1_pat_cut_score <- function(sd) {
  sd2 <- pmin(pmax(sd, -16), 16)
  factor(sd2, levels = score_levels, labels = score_labels)
}

time_levels <- c("Q1 → mitten av 4Q", "Sista halvan av 4Q")









ff1_pat_cell <- PAT_decision_test %>%
  dplyr::filter(
    !is.na(score_differential),
    !is.na(game_seconds_remaining),
    !is.na(qtr),
    !is.na(model_choice),
    !is.na(regret)
  ) %>%
  dplyr::filter(qtr %in% 1:4) %>%
  dplyr::mutate(
    time_bin  = ff1_pat_cut_time(game_seconds_remaining),
    score_bin = ff1_pat_cut_score(score_differential)
  ) %>%
  dplyr::mutate(
    time_bin  = factor(time_bin, levels = time_levels),
    score_bin = factor(score_bin, levels = score_labels)
  ) %>%
  dplyr::group_by(score_bin, time_bin) %>%
  dplyr::summarise(
    n = dplyr::n(),
    top_choice  = names(sort(table(model_choice), decreasing = TRUE))[1],
    mean_regret = mean(regret, na.rm = TRUE),
    .groups = "drop"
  )












p_pat_heatmap <- ggplot(ff1_pat_cell, aes(x = time_bin, y = score_bin, fill = mean_regret)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = top_choice), fontface = "bold", size = 3.6, color = "white") +
  scale_fill_gradient(low = "lightblue", high = "darkblue") +
  labs(
    title = "FF1 (PAT/2PT): Policy (text) + Mean regret (färg)",
    subtitle = "Score_diff bins: [-16] … [16] | Time bins: Q1→mitten av 4Q vs sista halvan av 4Q",
    x = "time",
    y = "score_diff",
    fill = "Mean regret"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(size = 11),
    axis.text.y = element_text(size = 9),
    plot.title = element_text(face = "bold")
  )

print(p_pat_heatmap)



###############
############### FF2 – WP-GLM utvärdering + Brier Score + Decilerna, osv
###############




kolumner <- c(
  "season","game_id","posteam",
  "score_differential","game_seconds_remaining","yardline_100","down","ydstogo"
)
no_kolumner <- setdiff(kolumner, names(current_status))
if (length(no_kolumner) > 0) stop("Saknar kolumner i current_status: ", paste(no_kolumner, collapse=", "))


if (!exists("schedule")) {
  schedule <- nflreadr::load_schedules(seasons = all_seasons)
}

match_winner <- schedule %>%
  transmute(
    game_id,
    winner = case_when(
      home_score > away_score ~ home_team,
      away_score > home_score ~ away_team,
      TRUE ~ NA_character_
    )
  )

state_train <- current_status %>%
  filter(season %in% train_seasons) %>%
  left_join(match_winner, by = "game_id") %>%
  mutate(posteam_won = as.integer(posteam == winner)) %>%
  filter(!is.na(posteam_won))





state_test <- current_status %>%
  filter(season %in% test_seasons) %>%
  left_join(match_winner, by = "game_id") %>%
  mutate(posteam_won = as.integer(posteam == winner)) %>%
  filter(!is.na(posteam_won))





cat("\n[FF2] Holdout klar. TRAIN n =", nrow(state_train), "| TEST n =", nrow(state_test), "\n")




################## FF2 – Utvärdering av WP-GLM på TEST-data (AUC, Brier, ROC + kalibrering i deciler)

wp_glm_ff2 <- wp_glm
cat("\n[FF2] wp_glm_ff2 = wp_glm (samma modell som används för besluten).\n")


state_test$wp_pred <- as.numeric(predict(wp_glm_ff2, newdata = state_test, type = "response"))

ok_test <- !is.na(state_test$posteam_won) & !is.na(state_test$wp_pred)
y_test  <- state_test$posteam_won[ok_test]
p_test  <- state_test$wp_pred[ok_test]

roc_obj_ff2 <- pROC::roc(response = y_test, predictor = p_test, quiet = TRUE)
auc_ff2     <- as.numeric(pROC::auc(roc_obj_ff2))

brier_ff2 <- mean((p_test - y_test)^2)

cat("\n[FF2] TEST-mått:\n")
cat("  AUC   =", round(auc_ff2, 4), "\n")
cat("  Brier =", signif(brier_ff2, 5), "\n")

pROC::plot.roc(roc_obj_ff2, print.auc = TRUE, legacy.axes = TRUE,
               main = "FF2: ROC (WP-GLM på TEST)")
abline(0, 1, lty = 2, col = "grey60")


ff2_calibration_deciles <- data.frame(
  y = y_test,
  p = p_test
) %>%
  mutate(decile = dplyr::ntile(p, 10)) %>%
  group_by(decile) %>%
  summarise(
    n = n(),
    pred_mean = mean(p, na.rm = TRUE),
    emp_win   = mean(y, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(decile)

cat("\n[FF2] Kalibrering (deciler) – objekt: ff2_calibration_deciles\n")
print(ff2_calibration_deciles)

plot(ff2_calibration_deciles$pred_mean, ff2_calibration_deciles$emp_win,
     xlab = "Predicerad win prob (mean per decil)",
     ylab = "Observerad win rate (per decil)",
     main = "FF2: Kalibrering i deciler (TEST)")
abline(0, 1, lty = 2, col = "grey60")


sm <- summary(wp_glm_ff2)$coefficients








ff2_coef_or <- data.frame(
  term   = rownames(sm),
  beta   = sm[, "Estimate"],
  se     = sm[, "Std. Error"],
  z      = sm[, "z value"],
  p      = sm[, "Pr(>|z|)"],
  stringsAsFactors = FALSE
)






zcrit <- qnorm(0.975)






ff2_coef_or <- ff2_coef_or %>%
  mutate(
    beta_low = beta - zcrit * se,
    beta_high = beta + zcrit * se,
    OR      = exp(beta),
    OR_low   = exp(beta_low),
    OR_high   = exp(beta_high)
  )

cat("\n[FF2] Koefficienter + OR/CI – objekt: ff2_coef_or\n")
print(ff2_coef_or)


p_par   <- length(coef(wp_glm_ff2))
n_train <- nrow(state_train)

lev    <- hatvalues(wp_glm_ff2)
cook   <- cooks.distance(wp_glm_ff2)
rdev_s <- rstandard(wp_glm_ff2, type = "deviance")
fit_tr <- fitted(wp_glm_ff2)



lev_grans  <- 2 * p_par / n_train
cook_grans <- 4 / n_train


# FF2 – Diagnostik-sammanfattning (train)
# Den här listan paketerar ihop nyckeltal från modell-diagnostiken för WP-GLM på TRAIN-data,
# Detta för att få en kort och snabb sammanfattning utan att behöva titta på samtliga plots.
#
# Syfte:
# Snabbt se om det finns tecken på att det finns en liten mängd observationer som är extrema när det kommer till att vara inflytelserika eller avvikande,
# Detta för att kunna göra en visuel undersökning



diag_summary_ff2 <- list(
  n_train = n_train,
  p_par = p_par,
  leverage_threshold = lev_grans,
  cooksD_threshold = cook_grans,
  max_leverage = max(lev, na.rm = TRUE),
  max_cooksD = max(cook, na.rm = TRUE),
  max_abs_std_deviance_resid = max(abs(rdev_s), na.rm = TRUE),
  n_high_leverage = sum(lev > lev_grans, na.rm = TRUE),
  n_high_cooksD = sum(cook > cook_grans, na.rm = TRUE),
  n_large_std_dev_resid = sum(abs(rdev_s) > 3, na.rm = TRUE)
)




cat("\n[FF2] Diagnostik-sammanfattning – objekt: diag_summary_ff2\n")
print(diag_summary_ff2)

plot(lev, rdev_s,
     xlab = "Leverage (hat-values)",
     ylab = "Standardiserad deviance residual",
     main = "FF2: Std deviance residuals vs leverage (TRAIN)")
abline(h = c(-3, 0, 3), lty = 2, col = "grey60")
abline(v = lev_grans, lty = 2, col = "grey60")





plot(cook, type = "h",
     main = "FF2: Cook's distance (TRAIN)",
     xlab = "Observation index", ylab = "Cook's D")
abline(h = cook_grans, lty = 2, col = "grey60")








plot(fit_tr, rdev_s,
     xlab = "Fitted probability (train)",
     ylab = "Standardiserad deviance residual",
     main = "FF2: Std deviance residuals vs fitted (TRAIN)")
abline(h = c(-3, 0, 3), lty = 2, col = "grey60")




mmp_vars <- c("score_differential","game_seconds_remaining","yardline_100","ydstogo")
mmp_vars <- mmp_vars[mmp_vars %in% names(state_train)]




MMP_N <- min(50000, nrow(state_train))
idx_mmp <- sample.int(nrow(state_train), size = MMP_N)



mmp_df <- state_train[idx_mmp, ] %>%
  mutate(
    y = posteam_won,
    p_hat = as.numeric(predict(wp_glm_ff2, newdata = ., type = "response"))
  )



# FF2 – MMP-plots (Model vs data)
# Den här loopen gör “marginal model plots” för varje variabel i mmp_vars (t.ex. score_differential, tid kvar, yardline_100, ydstogo).
# 1) Sätter fönstret till 2x2 rutor.
# 2) För varje variabel v: tar vi fram x (variabeln), y (faktiskt utfall: posteam_won) och p (modellens prediktion p_hat).
# 3) Filtrerar bort NA/icke-finit data .
# 4) anpassar två LOESS-kurvor:
#    - lo_y: hur utfallet Y i snitt beror på x (empiriskt mönster i datan)
#    - lo_p: hur modellens prediktion p_hat i genomsnitt beror på x (modellens “inlärda” monster)
# 5) Plottar punkterna (jitterad 0/1-y för att kunnasynas) och lägger på två olika kurvor:
#    - heldragen linje = data (Y)
#    - streckad linje = modell (p_hat)
# Här är Syftet att visuellt kunna se om modellen följer samma marginal samvaria som datan variablerna.



par(mfrow = c(2,2))
for (v in mmp_vars) {
  x <- mmp_df[[v]]
  ok <- is.finite(x) & !is.na(mmp_df$y) & !is.na(mmp_df$p_hat)
  x <- x[ok]
  y <- mmp_df$y[ok]
  p <- mmp_df$p_hat[ok]
  
  lo_y <- loess(y ~ x, span = 0.75, degree = 1)
  lo_p <- loess(p ~ x, span = 0.75, degree = 1)
  
  
  
  
  xs <- seq(min(x), max(x), length.out = 200)
  y_s <- predict(lo_y, newdata = data.frame(x = xs))
  p_s <- predict(lo_p, newdata = data.frame(x = xs))
  
  
  
  
  plot(x, jitter(y, amount = 0.05),
       pch = 16, cex = 0.3,
       xlab = v, ylab = "E(Y|x) / E(p_hat|x)",
       main = paste("MMP:", v))
  lines(xs, y_s, lwd = 2)
  lines(xs, p_s, lwd = 2, lty = 2)
  legend("topleft",
         legend = c("loess: data (Y)", "loess: model (p_hat)"),
         lty = c(1,2), bty = "n", cex = 0.8)
}
par(mfrow = c(1,1))

cat("\n[FF2] MMP-plots klara. (Subsample N =", MMP_N, ")\n")


####





###############
############### FF – Coach vs modell (TEST 2023–2024)
###############

# jämför “coach choice” vs “model choice”
# disagree rate + regret, både overall och i buckets



fourth_decision_test_ff3 <- fourth_decision_test %>%
  dplyr::filter(
    !is.na(actual_choice),
    !is.na(model_choice),
    !is.na(play_type),
    !(play_type %in% c("no_play", "qb_kneel")),
    !is.na(regret)
  )

PAT_decision_test_ff3 <- PAT_decision_test %>%
  dplyr::filter(
    !is.na(actual_choice),
    !is.na(model_choice),
    !is.na(regret)
  )

fourth_decision_test_ff3 %>%
  summarise(
    n = n(),
    n_actual_NA = sum(is.na(actual_choice)),
    n_model_NA  = sum(is.na(model_choice))
  )







#######
##########
####
########



ff3_fourth_overall <- fourth_decision_test_ff3 %>%
  mutate(
    disagree = actual_choice != model_choice
  ) %>%
  summarise(
    n = n(),
    disagree_rate = mean(disagree, na.rm = TRUE),
    mean_regret = mean(regret, na.rm = TRUE),
    mean_regret_when_disagree = mean(regret[disagree], na.rm = TRUE),
    median_regret_when_disagree = median(regret[disagree], na.rm = TRUE),
    p90_regret_when_disagree = quantile(regret[disagree], 0.90, na.rm = TRUE)
  )







ff3_fourth_buckets <- fourth_decision_test_ff3 %>%
  mutate(
    yard_bin  = cut_y(yardline_100),
    togo_bin  = cut_togo(ydstogo),
    time_bin  = cut_time(game_seconds_remaining),
    score_bin = cut_score(score_differential),
    disagree  = actual_choice != model_choice
  ) %>%
  group_by(yard_bin, togo_bin, time_bin, score_bin) %>%
  summarise(
    n = n(),
    disagree_rate = mean(disagree, na.rm = TRUE),
    n_disagree = sum(disagree, na.rm = TRUE),
    mean_regret_when_disagree = ifelse(
      sum(disagree, na.rm = TRUE) > 0,
      mean(regret[disagree], na.rm = TRUE),
      NA_real_
    ),
    .groups = "drop"
  )







ff3_pat_overall <- PAT_decision_test_ff3 %>%
  mutate(
    disagree = actual_choice != model_choice
  ) %>%
  summarise(
    n = n(),
    disagree_rate = mean(disagree, na.rm = TRUE),
    mean_regret = mean(regret, na.rm = TRUE),
    mean_regret_when_disagree = mean(regret[disagree], na.rm = TRUE),
    median_regret_when_disagree = median(regret[disagree], na.rm = TRUE),
    p90_regret_when_disagree = quantile(regret[disagree], 0.90, na.rm = TRUE)
  )







ff3_pat_buckets <- PAT_decision_test_ff3 %>%
  mutate(
    time_bin  = cut_time(game_seconds_remaining),
    score_bin = cut_score(score_differential),
    disagree  = actual_choice != model_choice
  ) %>%
  group_by(score_bin, time_bin) %>%
  summarise(
    n = n(),
    disagree_rate = mean(disagree, na.rm = TRUE),
    n_disagree = sum(disagree, na.rm = TRUE),
    mean_regret_when_disagree = ifelse(
      sum(disagree, na.rm = TRUE) > 0,
      mean(regret[disagree], na.rm = TRUE),
      NA_real_
    ),
    .groups = "drop"
  )





ff3_numeric_outputs <- list(
  fourth_overall = ff3_fourth_overall,
  pat_overall    = ff3_pat_overall,
  fourth_buckets = ff3_fourth_buckets,
  pat_buckets    = ff3_pat_buckets
)

ff3_numeric_outputs$fourth_overall
ff3_numeric_outputs$pat_overall




ff3_numeric_outputs$fourth_buckets %>%
  filter(n >= 25) %>%
  arrange(desc(disagree_rate)) %>%
  head(15)








ff3_numeric_outputs$fourth_buckets %>%
  filter(n >= 25, n_disagree >= 10) %>%
  arrange(desc(mean_regret_when_disagree)) %>%
  head(15)



ff3_numeric_outputs$pat_buckets %>%
  filter(n >= 25) %>%
  arrange(desc(disagree_rate)) %>%
  head(15)




ff3_numeric_outputs$pat_buckets %>%
  filter(n >= 25, n_disagree >= 10) %>%
  arrange(desc(mean_regret_when_disagree)) %>%
  head(15)



###############
############### FF3 (val fördelning, osv.)
###############


fourth_choice_dist <- dplyr::bind_rows(
  fourth_decision_test_ff3 %>% count(actual_choice, name="n") %>% mutate(type="Coach"),
  fourth_decision_test_ff3 %>% count(model_choice,  name="n") %>% mutate(type="Model")
) %>%
  group_by(type) %>% mutate(pct = n/sum(n)) %>% ungroup()

fourth_choice_dist






pat_choice_dist <- dplyr::bind_rows(
  PAT_decision_test_ff3 %>% count(actual_choice, name="n") %>% mutate(type="Coach"),
  PAT_decision_test_ff3 %>% count(model_choice,  name="n") %>% mutate(type="Model")
) %>%
  group_by(type) %>% mutate(pct = n/sum(n)) %>% ungroup()

pat_choice_dist







top4_regret <- ff3_numeric_outputs$fourth_buckets %>%
  filter(n >= 25, n_disagree >= 10) %>%
  arrange(desc(mean_regret_when_disagree)) %>%
  head(15)

top4_regret







top4_disagree <- ff3_numeric_outputs$fourth_buckets %>%
  filter(n >= 25) %>%
  arrange(desc(disagree_rate)) %>%
  head(15)

top4_disagree





topPAT_regret <- ff3_numeric_outputs$pat_buckets %>%
  filter(n >= 25, n_disagree >= 10) %>%
  arrange(desc(mean_regret_when_disagree)) %>%
  head(15)

topPAT_regret








topPAT_disagree <- ff3_numeric_outputs$pat_buckets %>%
  filter(n >= 25) %>%
  arrange(desc(disagree_rate)) %>%
  head(15)

topPAT_disagree






fourth_disagree_counts <- fourth_decision_test_ff3 %>%
  summarise(
    n = n(),
    n_disagree = sum(actual_choice != model_choice, na.rm=TRUE),
    pct_disagree = mean(actual_choice != model_choice, na.rm=TRUE)
  )
fourth_disagree_counts








pat_disagree_counts <- PAT_decision_test_ff3 %>%
  summarise(
    n = n(),
    n_disagree = sum(actual_choice != model_choice, na.rm=TRUE),
    pct_disagree = mean(actual_choice != model_choice, na.rm=TRUE)
  )
pat_disagree_counts



ff3_numeric_outputs$pat_buckets

ff3_numeric_outputs$fourth_buckets

ff3_numeric_outputs$pat_overall

ff3_numeric_outputs$fourth_overall



###############
############### FF3 – Top 5 mest “kostsamma” tillstånd
###############

# top5 states där de är oense och regret är hög i snitt



top5_fourth_costly <- ff3_fourth_buckets %>%
  dplyr::filter(n >= 25, n_disagree >= 10) %>%
  dplyr::arrange(dplyr::desc(mean_regret_when_disagree)) %>%
  dplyr::slice_head(n = 5)









cat("\nTOP 5 – 4TH DOWN (mest kostsamma, n>=25 & n_disagree>=10):\n")
print(top5_fourth_costly)


top5_pat_costly <- ff3_pat_buckets %>%
  dplyr::filter(n >= 25, n_disagree >= 10) %>%
  dplyr::arrange(dplyr::desc(mean_regret_when_disagree)) %>%
  dplyr::slice_head(n = 5)


cat("\nTOP 5 – PAT/2PT (mest kostsamma, n>=25 & n_disagree>=10):\n")
print(top5_pat_costly)




top5_fourth_costly_table <- top5_fourth_costly %>%
  dplyr::select(yard_bin, togo_bin, time_bin, score_bin,
                n, disagree_rate, n_disagree, mean_regret_when_disagree)



top5_pat_costly_table <- top5_pat_costly %>%
  dplyr::select(score_bin, time_bin,
                n, disagree_rate, n_disagree, mean_regret_when_disagree)








cat("\nCOPY-PASTE TABELL – 4TH DOWN:\n")
print(as.data.frame(top5_fourth_costly_table))

cat("\nCOPY-PASTE TABELL – PAT/2PT:\n")
print(as.data.frame(top5_pat_costly_table))
