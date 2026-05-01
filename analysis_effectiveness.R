
library(tidyverse)
library(readxl)
library(lme4)
library(lmerTest)
library(broom.mixed)
library(ggeffects)
library(patchwork)
library(writexl)


# 1. ЗАГРУЗКА ДАННЫХ

PATH <-   "/Users/aleksandrafilimonova/Desktop/учёба/диплом/эксперимент/анализ данных/all_users_bets_FINAL_itog.xlsx"

bets_raw <- read_excel(PATH, sheet = "Все ставки")
users_raw <- read_excel(PATH, sheet = "Сводка по пользователям")

cat("Лист 1 — ставки:", nrow(bets_raw), "строк,", ncol(bets_raw), "колонок\n")
cat("Лист 2 — участники:", nrow(users_raw), "строк\n")

cat("\nКолонки листа 1:\n")
print(names(bets_raw))
cat("\nКолонки листа 2:\n")
print(names(users_raw))

# 2. ПРИВЕДЕНИЕ ИМЁН КОЛОНОК

bets <- bets_raw %>%
  rename(
    user_id          = `ID пользователя`,
    match_file       = `Файл матча`,
    match_name       = `Матч`,
    team1            = `Команда 1`,
    team2            = `Команда 2`,
    score_bet        = `Ставка счёт (K1:K2)`,
    goals1_bet       = `Голы К1`,
    goals2_bet       = `Голы К2`,
    outcome_bet      = `Ставка на исход`,
    score_real       = `Реальный счёт матча`,
    winner_real      = `Реальный победитель`,
    won_text         = `Ставка выиграла`,
    won              = `Ставка выиграла_`,     
    payout_ue        = `Сумма в уе`,
    payout_rub       = `Сумма в руб`,
    coef             = `Коэффициент`,
    amount           = `Сумма ставки`,
    confidence       = `Уверенность (1-6)`,
    design           = `Дизайн (трактмент)`,
    time_on_page     = `Время на стр. (сек)`,
    gender           = `Пол`,
    age              = `Возраст`,
    education_high   = `Высшее образование`,
    work_study       = `Работа/Учёба`,
    income           = `Доход`,
    city             = `Город`,
    betting_freq     = `Частота ставок`,
    betting_freq_num = `Частота ставок (числ.)`,
    motivation       = `Мотивация`,
    earning_exp      = `Зарабатывает на ставках`,
    interess         = `Интерес к футболу (1-5)`,
    watch_freq       = `Частота просмотра`,
    watch_freq_num   = `Частота просмотра (числ.)`,
    self_conf        = `Самооценка (1-5)`,
    fav_team         = `Любимая команда`,
    total_earned     = `Итого заработано`,
    total_spent      = `Итого потрачено`,
    roi_pct          = `ROI (%)`,
    risk_q1          = `Риск Q1`,
    risk_q2          = `Риск Q2`
  )

users <- users_raw %>%
  rename(
    user_id            = `ID пользователя`,
    n_bets             = `Всего_ставок`,
    n_won              = `Выиграно_ставок`,
    n_lost             = `Проиграно_ставок`,
    win_rate_pct       = `Процент_выигрыша`,
    total_amount       = `Сумма_ставок`,
    mean_coef          = `Средний_коэф`,
    mean_confidence    = `Средняя_уверенность`,
    mean_time          = `Среднее_время_на_стр`,
    n_matches          = `Матчей_уникальных`,
    gender             = `Пол`,
    age                = `Возраст`,
    city               = `Город`,
    betting_freq       = `Частота ставок`,
    impulsivity_index  = `Индекс импульсивности`,
    total_earned       = `Итого заработано`,
    total_spent        = `Итого потрачено`,
    roi_pct            = `ROI (%)`
  )

# 3. ОЧИСТКА

cat("\n=== ДИАГНОСТИКА ЛИСТА 2 ===\n")

cat("Участники с < 13 реальных матчей:\n")
print(users %>% filter(n_matches < 13) %>%
        select(user_id, n_bets, n_won, n_matches, total_earned, roi_pct,
               city, betting_freq))

cat("\nПропуски в столбцах листа 2:\n")
print(users %>% summarise(across(everything(), ~sum(is.na(.)))) %>%
        pivot_longer(everything(), names_to = "col", values_to = "n_na") %>%
        filter(n_na > 0))

users_clean <- users %>%
  filter(
    !is.na(user_id),
    n_matches >= 10,           # участники с ≥ 10 матчами (не бросили в начале)
    !grepl("ТЕСТ|TEST|тест", city, ignore.case = TRUE),
    !grepl("ТЕСТ|TEST|тест", total_earned %>% as.character(), ignore.case = TRUE)
  ) %>%
  mutate(
    roi_correct = ifelse(total_spent > 0,
                         (total_earned - total_spent) / total_spent * 100,
                         NA_real_),
    net_result  = total_earned - total_spent,
    gender_num  = ifelse(gender == "Мужской", 1L, 0L),
    age_num = case_when(
      age == "18-20 лет"  ~ 19,
      age == "21-24 года" ~ 22,
      age == "25-34 года" ~ 29,
      age == "35-44 года" ~ 39,
      age == "45+ лет"    ~ 50,
      TRUE ~ NA_real_
    ),
    freq_num = case_when(
      betting_freq == "Никогда"              ~ 0,
      betting_freq == "Реже раза в месяц"    ~ 1,
      betting_freq == "1-2 раза в месяц"     ~ 2,
      betting_freq == "1-2 раза в неделю"    ~ 3,
      betting_freq == "Почти каждый день"    ~ 4,
      TRUE ~ NA_real_
    )
  )

cat("\nПосле очистки листа 2:", nrow(users_clean), "участников\n")

# --- Очистка листа 1 (ставки) ---
bets_clean <- bets %>%
  filter(
    !is.na(user_id),
    !str_detect(match_file, "TRAINING|Тренировочный"),   # убираем тренировочные
    !is.na(design),
    amount > 0,
    score_real != "нет данных",        # матч с известным результатом
    !is.na(won)
  ) %>%
  mutate(
    won           = as.integer(won),
    treatment     = factor(design, levels = c(0, 1),
                            labels = c("control", "treatment")),
    coef          = as.numeric(coef),
    amount        = as.numeric(amount),
    confidence    = as.numeric(confidence),
    time_on_page  = as.numeric(time_on_page),
    log_amount    = log(amount),
    log_time      = log(time_on_page + 1),
    
    pnl_bet       = ifelse(won == 1, amount * coef - amount, -amount),
    # Ожидаемая стоимость = amount * (1/coef) * coef - amount
    implied_prob  = 1 / coef
  ) %>%
  left_join(
    users_clean %>% select(user_id, impulsivity_index, freq_num,
                            mean_confidence, gender_num, age_num,
                            net_result, win_rate_pct, roi_correct),
    by = "user_id"
  )

cat("Ставки после очистки:", nrow(bets_clean), "| участников:",
    n_distinct(bets_clean$user_id), "\n")
cat("Из них выиграно:", sum(bets_clean$won, na.rm = TRUE),
    "(", round(mean(bets_clean$won, na.rm = TRUE)*100, 1), "%)\n")

# 4. ДАТАСЕТЫ ДЛЯ МОДЕЛЕЙ

# Базовые ковариаты
bets_base <- bets_clean %>%
  filter(!is.na(betting_freq_num), !is.na(interess), !is.na(self_conf))

# + время
bets_time <- bets_base %>% filter(!is.na(time_on_page), time_on_page > 0)

# + риск/импульсивность 
bets_risk <- bets_base %>%
  filter(!is.na(impulsivity_index), !is.na(risk_q2))

# + уверенность
bets_conf <- bets_base %>% filter(!is.na(confidence))

center <- function(x) x - mean(x, na.rm = TRUE)

bets_base <- bets_base %>%
  mutate(
    freq_c     = center(betting_freq_num),
    interess_c = center(interess),
    self_c     = center(self_conf)
  )

bets_time <- bets_time %>%
  mutate(freq_c = center(betting_freq_num),
         interess_c = center(interess), self_c = center(self_conf))

bets_risk <- bets_risk %>%
  mutate(freq_c = center(betting_freq_num), interess_c = center(interess),
         self_c = center(self_conf),
         impuls_c = center(impulsivity_index),
         risk_q2_c = center(risk_q2))

bets_conf <- bets_conf %>%
  mutate(freq_c = center(betting_freq_num), interess_c = center(interess),
         self_c = center(self_conf))

cat("\nРазмеры датасетов:\n")
cat(sprintf("  bets_base : %d ставок, %d участников\n",
            nrow(bets_base), n_distinct(bets_base$user_id)))
cat(sprintf("  bets_time : %d ставок, %d участников\n",
            nrow(bets_time), n_distinct(bets_time$user_id)))
cat(sprintf("  bets_risk : %d ставок, %d участников\n",
            nrow(bets_risk), n_distinct(bets_risk$user_id)))
cat(sprintf("  bets_conf : %d ставок, %d участников\n",
            nrow(bets_conf), n_distinct(bets_conf$user_id)))

# 5. ОПИСАТЕЛЬНАЯ СТАТИСТИКА ПО ЭФФЕКТИВНОСТИ

cat("\n=== ОПИСАТЕЛЬНАЯ СТАТИСТИКА: ВЫИГРЫШИ ===\n")

#На уровне ставки
desc_bet <- bets_base %>%
  group_by(treatment) %>%
  summarise(
    n_bets       = n(),
    n_users      = n_distinct(user_id),
    win_rate     = mean(won, na.rm = TRUE),
    mean_pnl     = mean(pnl_bet, na.rm = TRUE),
    median_pnl   = median(pnl_bet, na.rm = TRUE),
    mean_coef    = mean(coef, na.rm = TRUE),
    mean_amount  = mean(amount, na.rm = TRUE),
    mean_implied = mean(implied_prob, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(win_rate_pct = win_rate * 100)

print(desc_bet)

#На уровне участника
desc_user <- users_clean %>%
  summarise(
    n             = n(),
    mean_win_rate = mean(win_rate_pct, na.rm = TRUE),
    sd_win_rate   = sd(win_rate_pct, na.rm = TRUE),
    mean_roi      = mean(roi_correct, na.rm = TRUE),
    sd_roi        = sd(roi_correct, na.rm = TRUE),
    mean_net      = mean(net_result, na.rm = TRUE),
    n_positive    = sum(net_result > 0, na.rm = TRUE),
    n_negative    = sum(net_result < 0, na.rm = TRUE),
    n_zero        = sum(net_result == 0, na.rm = TRUE)
  )

cat("\nСтатистика по участникам:\n")
print(desc_user)

# 6. ВСПОМОГАТЕЛЬНАЯ ФУНКЦИЯ ДЛЯ ТАБЛИЦ МОДЕЛЕЙ

make_table <- function(..., names = NULL) {
  models <- list(...)
  if (is.null(names)) names <- paste0("M", seq_along(models))

  p_from_t <- function(t) 2 * (1 - pnorm(abs(t)))
  stars     <- function(p) case_when(
    p < .001 ~ "***", p < .01 ~ "**", p < .05 ~ "*", p < .1 ~ ".", TRUE ~ "")

  tabs <- map2(models, names, function(m, nm) {
    co <- summary(m)$coefficients
    tibble(
      term  = rownames(co),
      cell  = sprintf("%.3f%s (%.3f)",
                      co[, "Estimate"],
                      stars(p_from_t(co[, "t value"])),
                      co[, "Std. Error"]),
      model = nm
    )
  }) %>% bind_rows()

  wide <- tabs %>%
    pivot_wider(names_from = model, values_from = cell,
                values_fill = "—")

  footer <- tibble(term = c("─────", "N ставок", "N участников", "AIC"))
  for (i in seq_along(models)) {
    d  <- models[[i]]@frame
    nm <- names[i]
    footer[[nm]] <- c("─────",
                      as.character(nrow(d)),
                      as.character(n_distinct(d$user_id)),
                      sprintf("%.1f", AIC(models[[i]])))
  }
  bind_rows(wide, footer)
}

# 7. МОДЕЛИ Н1: ВЛИЯНИЕ ДИЗАЙНА НА ВЕРОЯТНОСТЬ ВЫИГРЫША

cat("\n\n=== МОДЕЛЬ Н1: ВЕРОЯТНОСТЬ ВЫИГРЫША (GLMER) ===\n")

m_win_1 <- glmer(won ~ treatment + (1 | user_id),
                 data   = bets_base,
                 family = binomial(link = "logit"))

m_win_2 <- glmer(won ~ treatment + freq_c + interess_c + self_c +
                   (1 | user_id),
                 data   = bets_base,
                 family = binomial(link = "logit"))

m_win_3 <- glmer(won ~ treatment + freq_c + interess_c + self_c +
                   impuls_c + risk_q2_c + (1 | user_id),
                 data   = bets_risk,
                 family = binomial(link = "logit"))

cat("\nM1 (базовая):\n"); print(summary(m_win_1)$coefficients)
cat("\nM2 (+ковариаты):\n"); print(summary(m_win_2)$coefficients)
cat("\nM3 (+риск):\n"); print(summary(m_win_3)$coefficients)

# Odds ratios
cat("\nOdds Ratios (exp(β)) — M2:\n")
print(exp(fixef(m_win_2)))

# Тест LRT: улучшает ли treatment модель?
cat("\nLRT (treatment vs null):\n")
m_win_null <- glmer(won ~ (1 | user_id), data = bets_base, family = binomial)
print(anova(m_win_null, m_win_1))

# 8. МОДЕЛИ: P&L ПО СТАВКЕ

cat("\n\n=== МОДЕЛЬ: P&L ПО СТАВКЕ (LMER) ===\n")

m_pnl_1 <- lmer(pnl_bet ~ treatment + (1 | user_id),
                data = bets_base, REML = FALSE)

m_pnl_2 <- lmer(pnl_bet ~ treatment + freq_c + interess_c + self_c +
                  (1 | user_id),
                data = bets_base, REML = FALSE)

m_pnl_3 <- lmer(pnl_bet ~ treatment + freq_c + interess_c + self_c +
                  impuls_c + risk_q2_c + (1 | user_id),
                data = bets_risk, REML = FALSE)

cat("\n--- Таблица: P&L ---\n")
tab_pnl <- make_table(m_pnl_1, m_pnl_2, m_pnl_3,
                      names = c("M1 (базовая)", "M2 (+ков.)", "M3 (+риск)"))
print(tab_pnl, n = Inf)

# 9. МОДЕЛЬ: ROI НА УРОВНЕ УЧАСТНИКА 

cat("\n\n=== МОДЕЛЬ: ROI УЧАСТНИКА (OLS, лист 2) ===\n")

users_model <- users_clean %>%
  filter(!is.na(roi_correct), !is.na(impulsivity_index)) %>%
  mutate(
    freq_c     = center(freq_num),
    impuls_c   = center(impulsivity_index),
    gender_c   = center(gender_num),
    age_c      = center(age_num),
    log_n_bets = log(n_bets)
  )

cat("N участников для модели ROI:", nrow(users_model), "\n")

# Базовая
lm_roi_1 <- lm(roi_correct ~ gender_c + age_c + freq_c, data = users_model)

# + импульсивность
lm_roi_2 <- lm(roi_correct ~ gender_c + age_c + freq_c + impuls_c,
               data = users_model)

# + количество ставок 
lm_roi_3 <- lm(roi_correct ~ gender_c + age_c + freq_c + impuls_c +
                 log_n_bets,
               data = users_model)

cat("\nМодель ROI — сводка:\n")
print(summary(lm_roi_1))
print(summary(lm_roi_2))
print(summary(lm_roi_3))

lm_net_1 <- lm(net_result ~ win_rate_pct + freq_c + impuls_c,
               data = users_model)
cat("\nМодель: net_result ~ win_rate + ковар.:\n")
print(summary(lm_net_1))

# 10. СВЯЗЬ УВЕРЕННОСТИ И ВЫИГРЫША

cat("\n\n=== КАЛИБРОВКА: УВЕРЕННОСТЬ vs ВЫИГРЫШ ===\n")

calib <- bets_conf %>%
  group_by(treatment, confidence) %>%
  summarise(
    n        = n(),
    win_rate = mean(won, na.rm = TRUE),
    .groups  = "drop"
  )

cat("\nWin rate по уровням уверенности:\n")
print(calib %>% pivot_wider(names_from = treatment,
                             values_from = c(win_rate, n)))

# GLMER: предсказывает ли уверенность выигрыш?
m_calib_1 <- glmer(won ~ confidence + treatment + (1 | user_id),
                   data = bets_conf, family = binomial)

m_calib_2 <- glmer(won ~ confidence * treatment + (1 | user_id),
                   data = bets_conf, family = binomial)

cat("\nКалибровка — коэффициенты M1:\n")
print(summary(m_calib_1)$coefficients)

cat("\nКалибровка — взаимодействие M2:\n")
print(summary(m_calib_2)$coefficients)

cat("\nOdds Ratio для уверенности:", exp(fixef(m_calib_1)["confidence"]), "\n")

# 11. КТО ВЫИГРЫВАЕТ БОЛЬШЕ ПРИ РАЗНЫХ ДИЗАЙНАХ?

cat("\n\n=== СКРИНИНГ МОДЕРАТОРОВ: ВЫИГРЫШ ===\n")

moderators_win <- c("freq_c", "interess_c", "self_c",
                    "gender_num", "watch_freq_num")

screen_win <- tibble(moderator = moderators_win) %>%
  mutate(
    p_interaction = map_dbl(moderator, function(var) {
      f <- as.formula(paste("won ~ treatment *", var, "+ (1 | user_id)"))
      m <- tryCatch(
        suppressMessages(
          glmer(f, data = bets_base %>%
                  mutate(watch_freq_num = as.numeric(watch_freq_num),
                         gender_num = as.integer(gender_num)),
                family = binomial, REML = FALSE)
        ),
        error = function(e) NULL
      )
      if (is.null(m)) return(NA_real_)
      co  <- summary(m)$coefficients
      row <- grep(paste0("treatment.*:", var, "|", var, ":.*treatment"),
                  rownames(co))
      if (length(row) == 0) return(NA_real_)
      t <- co[row, "z value"]
      2 * (1 - pnorm(abs(t)))
    })
  ) %>%
  arrange(p_interaction)

cat("p-значения взаимодействий (treatment × модератор → won):\n")
print(screen_win)

# 12. СТРАТИФИЦИРОВАННЫЙ АНАЛИЗ WIN RATE

run_win_subgroup <- function(data, label) {
  if (nrow(data) < 30 || n_distinct(data$user_id) < 8) return(NULL)
  m <- tryCatch(
    suppressMessages(glmer(won ~ treatment + (1 | user_id),
                           data = data, family = binomial)),
    error = function(e) NULL
  )
  if (is.null(m)) return(NULL)
  co <- summary(m)$coefficients["treatmenttreatment", ]
  p  <- 2 * (1 - pnorm(abs(co["z value"])))
  tibble(group = label, n_obs = nrow(data), n_users = n_distinct(data$user_id),
         beta_logit = co["Estimate"], se = co["Std. Error"],
         or = exp(co["Estimate"]),
         p = p,
         sig = case_when(p<.001~"***", p<.01~"**", p<.05~"*", p<.1~".", TRUE~""))
}

subgroup_win <- bind_rows(
  # По полу
  run_win_subgroup(bets_base %>% filter(gender_num == 0), "Женщины"),
  run_win_subgroup(bets_base %>% filter(gender_num == 1), "Мужчины"),
  # По опыту
  run_win_subgroup(
    bets_base %>% filter(betting_freq_num <= median(betting_freq_num, na.rm=TRUE)),
    "Редкие игроки"),
  run_win_subgroup(
    bets_base %>% filter(betting_freq_num > median(betting_freq_num, na.rm=TRUE)),
    "Частые игроки"),
  # По интересу к футболу
  run_win_subgroup(
    bets_base %>% filter(interess <= median(interess, na.rm=TRUE)),
    "Низкий интерес"),
  run_win_subgroup(
    bets_base %>% filter(interess > median(interess, na.rm=TRUE)),
    "Высокий интерес"),
  # По самооценке
  run_win_subgroup(
    bets_base %>% filter(self_conf <= median(self_conf, na.rm=TRUE)),
    "Низкая самооценка"),
  run_win_subgroup(
    bets_base %>% filter(self_conf > median(self_conf, na.rm=TRUE)),
    "Высокая самооценка")
)

cat("\n=== СТРАТИФИЦИРОВАННЫЙ АНАЛИЗ WIN RATE ===\n")
print(subgroup_win %>%
        mutate(result = sprintf("OR=%.2f%s (p=%.3f)", or, sig, round(p, 3))) %>%
        select(group, n_users, result))

# 13. ДИАГНОСТИКА ЛИСТА 2 

cat("\n\n=== ДИАГНОСТИКА ЛИСТА 2 ===\n")

check <- bets_clean %>%
  filter(!str_detect(match_file, "TRAINING|Тренировочный"),
         score_real != "нет данных") %>%
  group_by(user_id) %>%
  summarise(
    n_real_bets  = n(),
    win_rate_l1  = mean(won, na.rm = TRUE) * 100,
    .groups = "drop"
  ) %>%
  left_join(users_clean %>% select(user_id, win_rate_pct, n_bets, n_matches),
            by = "user_id") %>%
  mutate(
    diff = round(win_rate_l1 - win_rate_pct, 1),
    flag = abs(diff) > 5
  )

cat("Участники, у которых win_rate из листа 2 расходится с листом 1 (>5 пп):\n")
print(check %>% filter(flag) %>% arrange(desc(abs(diff))))


# Участники с n_bets > 14 
cat("\nУчастники с > 14 ставками в листе 2:\n")
print(users_clean %>% filter(n_bets > 14) %>%
        select(user_id, n_bets, n_won, win_rate_pct, total_earned))

# 14. ВИЗУАЛИЗАЦИЯ

col_ctrl <- "#4A90D9"
col_trt  <- "#E05A4E"
theme_dip <- theme_minimal(base_size = 13) +
  theme(plot.title      = element_text(face = "bold", size = 14),
        plot.subtitle   = element_text(color = "grey50", size = 11),
        legend.position = "bottom")


# Г1: Win rate по условию
g1 <- bets_base %>%
  group_by(treatment, match_file) %>%
  summarise(wr = mean(won, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x = treatment, y = wr, fill = treatment)) +
  geom_violin(alpha = .4, color = NA) +
  geom_boxplot(width = .15, outlier.shape = NA, alpha = .8) +
  geom_jitter(width = .08, alpha = .3, size = 1) +
  scale_fill_manual(values = c(col_ctrl, col_trt),
                    labels = c("Контроль", "Treatment")) +
  scale_y_continuous(labels = scales::percent) +
  labs(title    = "Win rate по матчу",
       subtitle = "Каждая точка — один матч у одного участника",
       x = NULL, y = "Доля выигрышей", fill = "Дизайн") +
  theme_dip
print(g1)

# Г2: P&L по ставке
g2 <- bets_base %>%
  ggplot(aes(x = treatment, y = pnl_bet, fill = treatment)) +
  geom_violin(alpha = .4, color = NA) +
  geom_boxplot(width = .12, outlier.shape = NA, alpha = .8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  scale_fill_manual(values = c(col_ctrl, col_trt),
                    labels = c("Контроль", "Treatment")) +
  labs(title    = "P&L по ставке",
       subtitle = "Положительные = выигрыш, отрицательные = проигрыш",
       x = NULL, y = "P&L (у.е.)", fill = "Дизайн") +
  theme_dip
print(g2)

# Г3: Калибровка уверенности
g3 <- calib %>%
  ggplot(aes(x = confidence, y = win_rate,
             color = treatment, group = treatment)) +
  geom_line(linewidth = 1.2) +
  geom_point(aes(size = n), alpha = .8) +
  geom_hline(yintercept = mean(bets_conf$won, na.rm = TRUE),
             linetype = "dashed", color = "grey60") +
  scale_color_manual(values = c(col_ctrl, col_trt),
                     labels = c("Контроль", "Treatment")) +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  labs(title    = "Калибровка: уверенность vs реальный выигрыш",
       subtitle = "Горизонталь — средний win rate; размер точки — число ставок",
       x = "Уверенность (1–6)", y = "Фактический win rate",
       color = "Дизайн", size = "N ставок") +
  theme_dip
print(g3)

# Г4: ROI участников
g4 <- users_clean %>%
  filter(!is.na(roi_correct)) %>%
  ggplot(aes(x = reorder(as.character(user_id), roi_correct),
             y = roi_correct, fill = roi_correct > 0)) +
  geom_col(alpha = .85) +
  geom_hline(yintercept = 0, color = "grey40") +
  scale_fill_manual(values = c(col_trt, col_ctrl),
                    labels = c("Убыток", "Прибыль")) +
  coord_flip() +
  labs(title    = "ROI по участнику",
       subtitle = "Лист 2; ROI = (заработано − потрачено) / потрачено × 100%",
       x = "ID участника", y = "ROI (%)", fill = NULL) +
  theme_dip + theme(axis.text.y = element_text(size = 7))
print(g4)

# Г5: Forest-plot стратифицированного анализа win rate
g5 <- subgroup_win %>%
  mutate(lo = beta_logit - 1.96 * se, hi = beta_logit + 1.96 * se,
         sig10 = p < .1) %>%
  ggplot(aes(x = beta_logit, y = reorder(group, beta_logit),
             xmin = lo, xmax = hi, color = sig10)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
  geom_errorbarh(height = .25, linewidth = 1) +
  geom_point(size = 3.5) +
  scale_color_manual(values = c("FALSE" = "grey70", "TRUE" = col_trt),
                     labels = c("p ≥ .10", "p < .10")) +
  labs(title    = "Эффект дизайна на win rate",
       subtitle = "β в логит-шкале, 95% ДИ",
       x = "β (treatment)", y = NULL, color = NULL) +
  theme_dip
print(g5)

library(tidyverse)

# Убираем Испанию–Аргентину
bets_calib <- bets_clean %>%
  filter(
    !str_detect(match_file, "TRAINING|Тренировочный"),
    !str_detect(match_name, "Испания|ISP_ARG"),   # явный фильтр
    score_real != "нет данных",
    !is.na(won),
    !is.na(confidence)
  )

# Агрегируем по матчу + условию
match_calib <- bets_calib %>%
  group_by(match_name, treatment) %>%
  summarise(
    n           = n(),
    win_rate    = mean(won, na.rm = TRUE),
    mean_conf   = mean(confidence, na.rm = TRUE),
    # Переводим уверенность (1–6) в "ожидаемую вероятность":
    # линейно на диапазон [20%, 55%] — примерный рыночный диапазон
    implied_pct = (mean_conf - 1) / 5 * (0.55 - 0.20) + 0.20,
    .groups = "drop"
  )

# Цвета и подписи
col_ctrl <- "#4A90D9"
col_trt  <- "#E8954A"

theme_dip <- theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(color = "grey50", size = 11),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

g_calib <- ggplot(match_calib,
                  aes(x = implied_pct, y = win_rate,
                      color = treatment, fill = treatment, size = n)) +
  
  geom_abline(slope = 1, intercept = 0,
              linetype = "dashed", color = "grey60", linewidth = 0.8) +
  
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.2,
              show.legend = FALSE) +
  
  geom_point(alpha = 0.75, shape = 21, stroke = 0.4,
             color = "white") +
  
  scale_color_manual(values = c("control" = col_ctrl, "treatment" = col_trt),
                     labels = c("Контроль", "Расширенная статистика")) +
  scale_fill_manual(values  = c("control" = col_ctrl, "treatment" = col_trt),
                    labels  = c("Контроль", "Расширенная статистика")) +
  scale_size_continuous(range = c(3, 14), guide = "none") +
  scale_x_continuous(labels = scales::percent, limits = c(0.20, 0.55)) +
  scale_y_continuous(labels = scales::percent, limits = c(-0.02, 0.55)) +
  
  labs(
    title    = "Калибровка по матчам (валидные матчи)",
    subtitle = sprintf("N матчей = %d | N наблюдений = %d",
                       n_distinct(match_calib$match_name), nrow(bets_calib)),
    x        = "Ожидаемая вероятность (уверенность)",
    y        = "Реальная доля побед",
    color    = "Группа",
    fill     = "Группа"
  ) +
  guides(color = guide_legend(override.aes = list(size = 5))) +
  theme_dip

print(g_calib)
ggsave("g_calibration_by_match.png", g_calib,
       width = 9, height = 6, dpi = 150)

# 15. СОХРАНЕНИЕ РЕЗУЛЬТАТОВ

char <- function(df) df %>% mutate(across(everything(), as.character))

write_xlsx(
  list(
    "0_описат_выигрыши"      = char(desc_bet),
    "1_won_glmer"            = char(
      bind_rows(
        tidy(m_win_1, effects = "fixed", conf.int = TRUE) %>% mutate(model = "M1"),
        tidy(m_win_2, effects = "fixed", conf.int = TRUE) %>% mutate(model = "M2"),
        tidy(m_win_3, effects = "fixed", conf.int = TRUE) %>% mutate(model = "M3")
      ) %>% mutate(or = exp(estimate))
    ),
    "2_pnl_lmer"             = char(tab_pnl),
    "3_roi_ols"              = char(
      bind_rows(
        tidy(lm_roi_1) %>% mutate(model = "M1 (демогр.)"),
        tidy(lm_roi_2) %>% mutate(model = "M2 (+impuls)"),
        tidy(lm_roi_3) %>% mutate(model = "M3 (+n_bets)")
      )
    ),
    "4_calibration"          = char(calib),
    "5_calibration_glmer"    = char(
      tidy(m_calib_1, effects = "fixed", conf.int = TRUE) %>%
        mutate(or = exp(estimate))
    ),
    "6_скрининг_модераторов" = char(screen_win),
    "7_стратификация_win"    = char(subgroup_win),
    "8_диагностика_лист2"    = char(check)
  ),
  path = "результаты_эффективность.xlsx"
)

# ─── 1. MAD уверенности по условиям ─────────────────────────────────────────

conf_spread <- bets_conf %>%
  group_by(user_id, treatment) %>%
  summarise(
    mean_conf = mean(confidence, na.rm = TRUE),
    mad_conf  = mean(abs(confidence - mean(confidence, na.rm = TRUE)),
                     na.rm = TRUE),
    sd_conf   = sd(confidence, na.rm = TRUE),
    n         = n(),
    .groups   = "drop"
  ) %>%
  filter(n >= 3)   

cat("\nСредний MAD уверенности по условиям:\n")
print(conf_spread %>%
        group_by(treatment) %>%
        summarise(
          mean_mad = mean(mad_conf, na.rm = TRUE),
          sd_mad   = sd(mad_conf,   na.rm = TRUE),
          mean_sd  = mean(sd_conf,  na.rm = TRUE),
          .groups  = "drop"
        ))

t_mad <- t.test(mad_conf ~ treatment, data = conf_spread)
cat(sprintf("\nt-тест MAD: t=%.3f, p=%.3f\n", t_mad$statistic, t_mad$p.value))

g_mad <- conf_spread %>%
  ggplot(aes(x = treatment, y = mad_conf, fill = treatment)) +
  geom_violin(alpha = .4, color = NA, trim = FALSE) +
  geom_boxplot(width = .15, outlier.shape = NA, alpha = .8) +
  geom_jitter(width = .08, alpha = .35, size = 1.5,
              aes(color = treatment)) +
  scale_fill_manual(values  = c("control" = col_ctrl, "treatment" = col_trt),
                    labels  = c("Контроль", "Расширенная статистика")) +
  scale_color_manual(values = c("control" = col_ctrl, "treatment" = col_trt),
                     guide  = "none") +
  annotate("text", x = 1.5, y = max(conf_spread$mad_conf, na.rm=TRUE) * .95,
           label = sprintf("p = %.3f", t_mad$p.value),
           size = 4, color = "grey40") +
  labs(
    title    = "Разброс уверенности внутри условия (по участнику)",
    subtitle = "MAD = среднее абсолютное отклонение от собственного среднего",
    x        = NULL,
    y        = "MAD уверенности",
    fill     = "Дизайн"
  ) +
  theme_dip

print(g_mad)
ggsave("g_mad_confidence.png", g_mad, width = 8, height = 6, dpi = 150)


# 2. Калибровка по участникам 
person_calib <- bets_conf %>%
  filter(
    !str_detect(match_file, "TRAINING|Тренировочный"),
    score_real != "нет данных",
    !is.na(won)
  ) %>%
  group_by(user_id, treatment) %>%
  summarise(
    n           = n(),
    win_rate    = mean(won, na.rm = TRUE),
    mean_conf   = mean(confidence, na.rm = TRUE),
    implied_pct = (mean(confidence, na.rm = TRUE) - 1) / 5 * (0.55 - 0.20) + 0.20,
    .groups     = "drop"
  ) %>%
  filter(n >= 3)   # минимум 3 ставки

cat("\nКалибровка по участникам — сводка:\n")
print(person_calib %>%
        group_by(treatment) %>%
        summarise(
          n_users     = n_distinct(user_id),
          mean_wr     = mean(win_rate, na.rm = TRUE),
          mean_conf   = mean(mean_conf, na.rm = TRUE),
          cor_wr_conf = cor(win_rate, mean_conf, use = "complete.obs"),
          .groups = "drop"
        ))

cat("\nКорреляция (уверенность ~ win_rate) по условиям:\n")
person_calib %>%
  group_by(treatment) %>%
  summarise(r = cor(mean_conf, win_rate, use = "complete.obs"),
            p = cor.test(mean_conf, win_rate)$p.value,
            .groups = "drop") %>%
  print()

g_person_calib <- ggplot(person_calib,
                         aes(x = implied_pct, y = win_rate,
                             color = treatment, fill = treatment, size = n)) +
  
  geom_abline(slope = 1, intercept = 0,
              linetype = "dashed", color = "grey60", linewidth = .8) +
  
  geom_smooth(method = "lm", se = TRUE, linewidth = 1.2,
              alpha = .15, show.legend = FALSE) +
  
  geom_point(alpha = .65, shape = 21, stroke = .4, color = "white") +
  
  scale_color_manual(values = c("control" = col_ctrl, "treatment" = col_trt),
                     labels = c("Контроль", "Расширенная статистика")) +
  scale_fill_manual(values  = c("control" = col_ctrl, "treatment" = col_trt),
                    labels  = c("Контроль", "Расширенная статистика")) +
  scale_size_continuous(range = c(2, 9), guide = "none") +
  scale_x_continuous(labels = scales::percent,
                     limits = c(.18, .57)) +
  scale_y_continuous(labels = scales::percent,
                     limits = c(-.02, .60)) +
  
  annotate("text", x = .20, y = .56, hjust = 0, size = 3.5,
           color = col_ctrl,
           label = sprintf("Контроль: r = %.2f",
                           cor(person_calib$mean_conf[person_calib$treatment=="control"],
                               person_calib$win_rate[person_calib$treatment=="control"],
                               use="complete.obs"))) +
  annotate("text", x = .20, y = .51, hjust = 0, size = 3.5,
           color = col_trt,
           label = sprintf("Treatment: r = %.2f",
                           cor(person_calib$mean_conf[person_calib$treatment=="treatment"],
                               person_calib$win_rate[person_calib$treatment=="treatment"],
                               use="complete.obs"))) +
  
  labs(
    title    = "Калибровка уверенности по участникам",
    subtitle = sprintf("Каждая точка — один участник; N = %d; размер = число ставок",
                       n_distinct(person_calib$user_id)),
    x        = "Средняя уверенность участника → implied prob.",
    y        = "Реальная доля побед",
    color    = "Группа",
    fill     = "Группа"
  ) +
  guides(color = guide_legend(override.aes = list(size = 5))) +
  theme_dip

print(g_person_calib)
ggsave("g_calibration_by_person.png", g_person_calib,
       width = 9, height = 6, dpi = 150)


# ФИЛЬТРАЦИЯ "АВТОМАТИЧЕСКИХ" УЧАСТНИКОВ + ПЕРЕСЧЁТ ГРАФИКОВ

sd_by_person <- bets_conf %>%
  group_by(user_id, treatment) %>%
  summarise(sd_conf = sd(confidence, na.rm = TRUE),
            n       = n(),
            .groups = "drop")

cat("Участники с SD = 0 хотя бы в одном условии:\n")
zero_sd_users <- sd_by_person %>%
  filter(sd_conf == 0 | is.na(sd_conf)) %>%
  pull(user_id) %>% unique()
cat("N =", length(zero_sd_users), "\n")
print(zero_sd_users)

ggplot(sd_by_person %>% filter(!is.na(sd_conf)),
       aes(x = sd_conf, fill = treatment)) +
  geom_histogram(bins = 30, alpha = .6, position = "identity") +
  scale_fill_manual(values = c("control" = col_ctrl, "treatment" = col_trt)) +
  geom_vline(xintercept = 0.5, linetype = "dashed", color = "grey40") +
  labs(title = "Распределение SD уверенности по участнику",
       subtitle = "Пунктир = возможный порог отсечения",
       x = "SD уверенности", y = "N участников", fill = "Дизайн") +
  theme_dip

# ─── Определяем "автоматических" участников ──────────────────────────────────
# Критерий: SD < 0.5 В ОБОИХ условиях (человек не меняет уверенность вообще)

non_varying_users <- sd_by_person %>%
  group_by(user_id) %>%
  summarise(max_sd = max(sd_conf, na.rm = TRUE), .groups = "drop") %>%
  filter(max_sd < 0.5) %>%   # ← порог, поиграй с ним
  pull(user_id)

cat("\nУчастники с max SD < 0.5 (кандидаты на удаление):", 
    length(non_varying_users), "\n")

person_calib_filtered <- person_calib %>%
  filter(!user_id %in% non_varying_users)

conf_spread_filtered <- conf_spread %>%
  filter(!user_id %in% non_varying_users)

cat("Осталось участников в калибровке:", 
    n_distinct(person_calib_filtered$user_id), "\n")


cat("\nКорреляции ПОСЛЕ фильтрации:\n")
person_calib_filtered %>%
  group_by(treatment) %>%
  summarise(
    n     = n(),
    r     = cor(mean_conf, win_rate, use = "complete.obs"),
    p     = cor.test(mean_conf, win_rate)$p.value,
    .groups = "drop"
  ) %>% print()


t_mad_filt <- t.test(mad_conf ~ treatment, data = conf_spread_filtered)

g_mad_filtered <- conf_spread_filtered %>%
  ggplot(aes(x = treatment, y = mad_conf, fill = treatment)) +
  geom_violin(alpha = .4, color = NA, trim = FALSE) +
  geom_boxplot(width = .15, outlier.shape = NA, alpha = .8) +
  geom_jitter(width = .08, alpha = .35, size = 1.5,
              aes(color = treatment)) +
  scale_fill_manual(values  = c("control" = col_ctrl, "treatment" = col_trt),
                    labels  = c("Контроль", "Расширенная статистика")) +
  scale_color_manual(values = c("control" = col_ctrl, "treatment" = col_trt),
                     guide  = "none") +
  annotate("text", x = 1.5, 
           y = max(conf_spread_filtered$mad_conf, na.rm = TRUE) * .95,
           label = sprintf("p = %.3f", t_mad_filt$p.value),
           size = 4, color = "grey40") +
  labs(
    title    = "Разброс уверенности (без «автоматических» участников)",
    subtitle = sprintf("Исключены %d участников с max SD < 0.5; N = %d",
                       length(non_varying_users),
                       n_distinct(conf_spread_filtered$user_id)),
    x = NULL, y = "MAD уверенности", fill = "Дизайн"
  ) +
  theme_dip

print(g_mad_filtered)
ggsave("g_mad_filtered.png", g_mad_filtered, width = 8, height = 6, dpi = 150)


r_ctrl <- cor(
  person_calib_filtered$mean_conf[person_calib_filtered$treatment == "control"],
  person_calib_filtered$win_rate[person_calib_filtered$treatment  == "control"],
  use = "complete.obs")

r_trt <- cor(
  person_calib_filtered$mean_conf[person_calib_filtered$treatment == "treatment"],
  person_calib_filtered$win_rate[person_calib_filtered$treatment  == "treatment"],
  use = "complete.obs")

g_person_calib_filtered <- ggplot(person_calib_filtered,
                                  aes(x = implied_pct, y = win_rate,
                                      color = treatment, fill = treatment, size = n)) +
  
  geom_abline(slope = 1, intercept = 0,
              linetype = "dashed", color = "grey60", linewidth = .8) +
  
  geom_smooth(method = "lm", se = TRUE, linewidth = 1.2,
              alpha = .15, show.legend = FALSE) +
  
  geom_point(alpha = .65, shape = 21, stroke = .4, color = "white") +
  
  scale_color_manual(values = c("control" = col_ctrl, "treatment" = col_trt),
                     labels = c("Контроль", "Расширенная статистика")) +
  scale_fill_manual(values  = c("control" = col_ctrl, "treatment" = col_trt),
                    labels  = c("Контроль", "Расширенная статистика")) +
  scale_size_continuous(range = c(2, 9), guide = "none") +
  scale_x_continuous(labels = scales::percent, limits = c(.18, .57)) +
  scale_y_continuous(labels = scales::percent, limits = c(-.02, .65)) +
  
  annotate("text", x = .20, y = .62, hjust = 0, size = 3.5,
           color = col_ctrl,
           label = sprintf("Контроль: r = %.2f", r_ctrl)) +
  annotate("text", x = .20, y = .57, hjust = 0, size = 3.5,
           color = col_trt,
           label = sprintf("Treatment: r = %.2f", r_trt)) +
  
  labs(
    title    = "Калибровка уверенности по участникам (без «автоматических»)",
    subtitle = sprintf("N = %d участников; исключены те, кто не варьировал уверенность",
                       n_distinct(person_calib_filtered$user_id)),
    x     = "Средняя уверенность участника → implied prob.",
    y     = "Реальная доля побед",
    color = "Группа", fill = "Группа"
  ) +
  guides(color = guide_legend(override.aes = list(size = 5))) +
  theme_dip

print(g_person_calib_filtered)
ggsave("g_calibration_person_filtered.png", g_person_calib_filtered,
       width = 9, height = 6, dpi = 150)

# Сравнение: до и после фильтрации 

cat("\n=== СРАВНЕНИЕ ДО И ПОСЛЕ ФИЛЬТРАЦИИ ===\n")
cat(sprintf("Полная выборка:      контроль r=%.2f, treatment r=%.2f\n",
            cor(person_calib$mean_conf[person_calib$treatment=="control"],
                person_calib$win_rate[person_calib$treatment=="control"],
                use="complete.obs"),
            cor(person_calib$mean_conf[person_calib$treatment=="treatment"],
                person_calib$win_rate[person_calib$treatment=="treatment"],
                use="complete.obs")))
cat(sprintf("Без автоматических:  контроль r=%.2f, treatment r=%.2f\n",
            r_ctrl, r_trt))

# ДОПОЛНИТЕЛЬНАЯ ФИЛЬТРАЦИЯ: убираем участников с 0% побед в любом условии

zero_winrate_users <- person_calib_filtered %>%
  filter(win_rate == 0) %>%
  pull(user_id) %>% unique()

cat("Участников с 0% побед хотя бы в одном условии:",
    length(zero_winrate_users), "\n")

person_calib_filtered %>%
  filter(user_id %in% zero_winrate_users) %>%
  select(user_id, treatment, n, win_rate, mean_conf) %>%
  arrange(user_id, treatment) %>%
  print(n = 40)

person_calib_clean <- person_calib_filtered %>%
  filter(!user_id %in% zero_winrate_users)

cat("\nОсталось участников:", n_distinct(person_calib_clean$user_id), "\n")

cat("\nКорреляции после двойной фильтрации:\n")
person_calib_clean %>%
  group_by(treatment) %>%
  summarise(
    n = n(),
    r = cor(mean_conf, win_rate, use = "complete.obs"),
    p = cor.test(mean_conf, win_rate)$p.value,
    .groups = "drop"
  ) %>% print()

r_ctrl_c <- cor(
  person_calib_clean$mean_conf[person_calib_clean$treatment == "control"],
  person_calib_clean$win_rate[person_calib_clean$treatment  == "control"],
  use = "complete.obs")

r_trt_c <- cor(
  person_calib_clean$mean_conf[person_calib_clean$treatment == "treatment"],
  person_calib_clean$win_rate[person_calib_clean$treatment  == "treatment"],
  use = "complete.obs")

p_ctrl_c <- cor.test(
  person_calib_clean$mean_conf[person_calib_clean$treatment == "control"],
  person_calib_clean$win_rate[person_calib_clean$treatment  == "control"])$p.value

p_trt_c <- cor.test(
  person_calib_clean$mean_conf[person_calib_clean$treatment == "treatment"],
  person_calib_clean$win_rate[person_calib_clean$treatment  == "treatment"])$p.value

g_calib_clean <- ggplot(person_calib_clean,
                        aes(x = implied_pct, y = win_rate,
                            color = treatment, fill = treatment, size = n)) +
  
  geom_abline(slope = 1, intercept = 0,
              linetype = "dashed", color = "grey60", linewidth = .8) +
  
  geom_smooth(method = "lm", se = TRUE, linewidth = 1.2,
              alpha = .15, show.legend = FALSE) +
  
  geom_point(alpha = .70, shape = 21, stroke = .4, color = "white") +
  
  scale_color_manual(values = c("control" = col_ctrl, "treatment" = col_trt),
                     labels = c("Контроль", "Расширенная статистика")) +
  scale_fill_manual(values  = c("control" = col_ctrl, "treatment" = col_trt),
                    labels  = c("Контроль", "Расширенная статистика")) +
  scale_size_continuous(range = c(2, 9), guide = "none") +
  scale_x_continuous(labels = scales::percent, limits = c(.18, .57)) +
  scale_y_continuous(labels = scales::percent, limits = c(0, .65)) +
  
  annotate("text", x = .20, y = .62, hjust = 0, size = 3.5,
           color = col_ctrl,
           label = sprintf("Контроль:  r = %.2f (p = %.2f)", r_ctrl_c, p_ctrl_c)) +
  annotate("text", x = .20, y = .57, hjust = 0, size = 3.5,
           color = col_trt,
           label = sprintf("Treatment: r = %.2f (p = %.2f)", r_trt_c, p_trt_c)) +
  
  labs(
    title    = "Калибровка уверенности (осмысленные участники)",
    subtitle = sprintf(
      "N = %d; исключены: %d «автоматических» + %d с 0%% побед",
      n_distinct(person_calib_clean$user_id),
      length(non_varying_users),
      length(zero_winrate_users)),
    x     = "Средняя уверенность участника → implied prob.",
    y     = "Реальная доля побед",
    color = "Группа", fill = "Группа"
  ) +
  guides(color = guide_legend(override.aes = list(size = 5))) +
  theme_dip

print(g_calib_clean)
ggsave("g_calibration_clean.png", g_calib_clean,
       width = 9, height = 6, dpi = 150)

# Сводная таблица всех трёх версий

cat("\n=== СВОДКА КОРРЕЛЯЦИЙ ПО ТРЁМ ВЕРСИЯМ ВЫБОРКИ ===\n")
cat(sprintf("1. Полная:                   контроль r=%.2f, treatment r=%.2f\n",
            cor(person_calib$mean_conf[person_calib$treatment=="control"],
                person_calib$win_rate[person_calib$treatment=="control"],
                use="complete.obs"),
            cor(person_calib$mean_conf[person_calib$treatment=="treatment"],
                person_calib$win_rate[person_calib$treatment=="treatment"],
                use="complete.obs")))
cat(sprintf("2. Без автоматических:       контроль r=%.2f, treatment r=%.2f\n",
            r_ctrl, r_trt))
cat(sprintf("3. Без автомат. + без 0%%:    контроль r=%.2f, treatment r=%.2f\n",
            r_ctrl_c, r_trt_c))

