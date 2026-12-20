# =====================================================================
# 기초학력 전학공 신규 운영 효과 분석
# 조건부 지역 독립성 검정, aDID, ANCOVA 및 DID
# =====================================================================

# ---------------------------------------------------------------------
# 0. 패키지 준비 및 경로 설정
# ---------------------------------------------------------------------
required_packages <- c("haven", "dplyr", "tidyr", "purrr", "ggplot2", "readr", "tibble")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(ggplot2)
  library(readr)
  library(tibble)
})

OUTPUT_DIR <- "output"
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)

# SPSS의 값 라벨을 제거하고 숫자형으로 변환합니다.
to_numeric <- function(x) {
  as.numeric(haven::zap_labels(haven::zap_missing(x)))
}

# 분석에 사용하는 원자료 파일명입니다.
source_files <- c(
  "1_school"   = "1차년도_경기기초학력_학교.sav",
  "1_student"  = "1차년도_경기기초학력_학생.sav",
  "1_parent"   = "1차년도_경기기초학력_학부모.sav",
  "2_school"   = "2차년도_경기기초학력_학교.sav",
  "2_student"  = "2차년도_경기기초학력_학생.sav",
  "3_school"   = "3차년도_경기기초학력_학교.sav",
  "3_student"  = "3차년도_경기기초학력_학생.sav"
)

# 파일명과 자료 종류를 지정해 SPSS 자료를 읽습니다.
read_sav_file <- function(year, type) {
  key <- paste(year, type, sep = "_")
  if (!key %in% names(source_files)) {
    stop("지정하지 않은 자료 종류입니다: ", key)
  }
  file_path <- unname(source_files[[key]])
  if (!file.exists(file_path)) {
    missing_files <- source_files[!file.exists(unname(source_files))]
    stop(
      "작업 디렉터리에서 다음 원자료 파일을 찾을 수 없습니다: ",
      paste(unname(missing_files), collapse = "\n")
    )
  }
  dat <- haven::read_sav(file_path)
  names(dat) <- trimws(names(dat))

  # 학생 자료는 변수명 또는 SPSS 변수 설명을 이용해 주요 변수를 확인합니다.
  if (type == "student") {
    variable_labels <- vapply(dat, function(x) {
      label <- attr(x, "label")
      if (is.null(label)) "" else as.character(label)
    }, character(1))

    resolve_variable <- function(target, label_pattern) {
      exact <- which(toupper(names(dat)) == toupper(target))
      if (length(exact) == 1) return(names(dat)[exact])

      by_label <- which(grepl(label_pattern, variable_labels, perl = TRUE))
      if (length(by_label) == 1) return(names(dat)[by_label])

      stop(
        "학생 자료에서 '", target, "' 변수를 확인할 수 없습니다.\n",
        "읽은 파일: ", normalizePath(file_path, winslash = "/", mustWork = FALSE), "\n",
        "확인한 변수명: ", paste(names(dat), collapse = ", "), "\n",
        "해당 변수의 SPSS 변수 설명도 확인했지만 일치하는 변수를 찾지 못했습니다."
      )
    }

    required_student_vars <- c(
      STUID = resolve_variable("STUID", "학생\\s*아이디"),
      SCHID = resolve_variable("SCHID", "학교\\s*아이디"),
      MAT_SS = resolve_variable("MAT_SS", "수직척도점수.*수리력"),
      LIT_SS = resolve_variable("LIT_SS", "수직척도점수.*문식력")
    )

    # 변수명이 다르게 저장된 경우 표준 분석 변수명으로 맞춥니다.
    for (target in names(required_student_vars)) {
      source_name <- unname(required_student_vars[[target]])
      if (source_name != target) {
        names(dat)[match(source_name, names(dat))] <- target
      }
    }
  }

  numeric_vars <- c("STUID", "SCHID", "MAT_SS", "LIT_SS", "Q4_1", "Q5_1", "Q3_3_5", "Q1_12")
  dat %>% mutate(across(any_of(numeric_vars), to_numeric))
}

# ---------------------------------------------------------------------
# 1. 원자료 연결 및 분석 표본 구성
# ---------------------------------------------------------------------
prepare_analysis_data <- function() {

  # 1-1. 학교별 전학공 운영 여부
  school1 <- read_sav_file(1, "school") %>% select(SCHID, op1 = Q4_1)
  school2 <- read_sav_file(2, "school") %>% select(SCHID, op2 = Q4_1)
  school3 <- read_sav_file(3, "school") %>% select(SCHID, op3 = Q4_1)

  eligible_schools <- school1 %>%
    inner_join(school2, by = "SCHID") %>%
    inner_join(school3, by = "SCHID") %>%
    filter(op1 == 2, op2 == 2) %>%
    mutate(T = case_when(op3 == 1 ~ 1, op3 == 2 ~ 0, TRUE ~ NA_real_)) %>%
    filter(!is.na(T))

  # 1-2. 세 조사 시점의 학생 자료를 학생 및 학교 식별자로 연결
  stu1 <- read_sav_file(1, "student") %>%
    select(STUID, SCHID, mat1 = MAT_SS, lit1 = LIT_SS)
  stu2 <- read_sav_file(2, "student") %>%
    select(STUID, SCHID, mat2 = MAT_SS, lit2 = LIT_SS)
  stu3 <- read_sav_file(3, "student") %>%
    select(STUID, SCHID, mat3 = MAT_SS, lit3 = LIT_SS)

  stopifnot(!anyDuplicated(stu1[c("STUID", "SCHID")]))
  stopifnot(!anyDuplicated(stu2[c("STUID", "SCHID")]))
  stopifnot(!anyDuplicated(stu3[c("STUID", "SCHID")]))

  stopifnot(!anyDuplicated(school1$SCHID))
  stopifnot(!anyDuplicated(school2$SCHID))
  stopifnot(!anyDuplicated(school3$SCHID))

  student_panel <- stu1 %>%
    inner_join(stu2, by = c("STUID", "SCHID")) %>%
    inner_join(stu3, by = c("STUID", "SCHID")) %>%
    inner_join(eligible_schools %>% select(SCHID, T), by = "SCHID")

  # 이상 가능성 학생은 학부모 자료 결합이나 탐지변수 결측 여부와
  # 무관하게 학생 패널에서 먼저 확인합니다.
  flagged_students <- student_panel %>%
    filter((mat3 - mat1) <= -20, (lit3 - lit1) <= -20)
  flagged_schools <- unique(flagged_students$SCHID)
  if (length(flagged_schools) != 1) {
    stop("두 점수가 각각 20점 이상 하락한 학생이 속한 학교가 1개교인지 확인하십시오. 현재 학교 수: ",
         length(flagged_schools))
  }
  if (nrow(flagged_students) != 3) {
    warning("이상 가능성 학생 수가 원고의 3명과 다릅니다. 현재 학생 수: ", nrow(flagged_students))
  }
  if (any(flagged_students$T != 0)) {
    stop("이상 가능성 학생이 속한 학교가 미운영 학교인지 확인하십시오.")
  }

  # 1-3. 1차년도 학부모 자료에서 탐지변수 구성
  parent1 <- read_sav_file(1, "parent") %>%
    select(
      STUID, SCHID,
      economic_raw = Q5_1,
      openclass_raw = Q3_3_5,
      books_raw = Q1_12
    )
  stopifnot(!anyDuplicated(parent1[c("STUID", "SCHID")]))

  analysis_all <- student_panel %>%
    inner_join(parent1, by = c("STUID", "SCHID")) %>%
    mutate(
      economic = economic_raw,
      # 원자료 코드: 공개수업 미참여=1, 참여=2
      openclass = case_when(openclass_raw == 1 ~ 0,
                            openclass_raw == 2 ~ 1,
                            TRUE ~ NA_real_),
      # 원자료 코드: 책 없음=8, 나머지 1~7은 그대로 유지
      books = case_when(books_raw == 8 ~ 0,
                        books_raw %in% 1:7 ~ books_raw,
                        TRUE ~ NA_real_),
      math_change_13 = mat3 - mat1,
      lit_change_13 = lit3 - lit1
    ) %>%
    filter(complete.cases(mat1, mat3, lit1, lit3,
                          economic, openclass, books, T, SCHID))

  # 1-4. 이상 가능성이 있는 학교를 제외하여 주 분석 표본 구성
  main_data <- analysis_all %>%
    filter(!SCHID %in% flagged_schools)

  sample_check <- tibble(
    집단 = c("전체", "처치집단", "비교집단"),
    학교수 = c(
      n_distinct(main_data$SCHID),
      n_distinct(main_data$SCHID[main_data$T == 1]),
      n_distinct(main_data$SCHID[main_data$T == 0])
    ),
    학생수 = c(
      nrow(main_data),
      sum(main_data$T == 1),
      sum(main_data$T == 0)
    )
  )
  print(sample_check)

  # 원고에 보고한 표본 수를 점검합니다.
  if (nrow(main_data) != 389 || n_distinct(main_data$SCHID) != 23 ||
      sum(main_data$T == 1) != 64 || sum(main_data$T == 0) != 325) {
    warning("주 분석 표본 수가 원고 보고값(23개교, 389명; 처치 5개교 64명, 비교 18개교 325명)과 다릅니다.")
  }

  list(main = main_data,
       eligible_schools = eligible_schools,
       flagged_students = flagged_students,
       flagged_schools = flagged_schools,
       sample_check = sample_check)
}

# ---------------------------------------------------------------------
# 2. 학교 수준 군집강건 분산 추정 함수
# ---------------------------------------------------------------------
cluster_vcov <- function(X, residuals, cluster) {
  X <- as.matrix(X)
  cluster <- as.factor(cluster)
  n <- nrow(X)
  k <- ncol(X)
  G <- nlevels(cluster)
  if (G < 2) stop("군집 수가 2개 미만입니다.")

  bread <- solve(crossprod(X))
  score_i <- sweep(X, 1, residuals, FUN = "*")
  score_g <- rowsum(score_i, group = cluster, reorder = FALSE)
  correction <- (G / (G - 1)) * ((n - 1) / (n - k))
  bread %*% (correction * crossprod(score_g)) %*% bread
}

# ---------------------------------------------------------------------
# 3. 조건부 지역 독립성 검정: 학교 군집강건 델타 방법
# ---------------------------------------------------------------------
# 테트라드 = Cov(P,C1)*Cov(Y,C2) - Cov(P,C2)*Cov(Y,C1)
#
# 공분산 추정량의 영향함수를 학생별로 계산한 뒤 학교별 합산합니다.
# 기존 개인 단위 정규이론 공분산 공식 대신 학교 군집강건 샌드위치
# 분산을 사용합니다. 검정은 처치/비교집단별로 별도 수행합니다.
test_tetrad_cluster <- function(data, outcome, pre, detect1, detect2,
                                 group, cluster = "SCHID") {
  vars <- c(outcome, pre, detect1, detect2, group, cluster)
  dat <- data %>% select(all_of(vars)) %>% drop_na()
  group_values <- sort(unique(dat[[group]]))
  out <- vector("list", length(group_values))

  for (j in seq_along(group_values)) {
    g <- group_values[j]
    d <- dat[dat[[group]] == g, , drop = FALSE]
    N <- nrow(d)
    cluster_id <- as.factor(d[[cluster]])
    J <- nlevels(cluster_id)

    if (N < 5 || J < 2) {
      out[[j]] <- tibble(
        group_value = g, n = N, schools = J,
        tetrad = NA_real_, se_cluster = NA_real_,
        statistic = NA_real_, df = NA_real_, p_raw = NA_real_
      )
      next
    }

    # 공분산은 영향함수와 일치하도록 분모 N을 사용합니다.
    cov_n <- function(x, y) mean((x - mean(x)) * (y - mean(y)))
    s_pc1 <- cov_n(d[[pre]], d[[detect1]])
    s_yc2 <- cov_n(d[[outcome]], d[[detect2]])
    s_pc2 <- cov_n(d[[pre]], d[[detect2]])
    s_yc1 <- cov_n(d[[outcome]], d[[detect1]])

    # 테트라드 추정량
    tau <- s_pc1 * s_yc2 - s_pc2 * s_yc1

    # 네 공분산 추정량의 학생별 영향함수
    psi <- cbind(
      (d[[pre]] - mean(d[[pre]])) *
        (d[[detect1]] - mean(d[[detect1]])) - s_pc1,
      (d[[outcome]] - mean(d[[outcome]])) *
        (d[[detect2]] - mean(d[[detect2]])) - s_yc2,
      (d[[pre]] - mean(d[[pre]])) *
        (d[[detect2]] - mean(d[[detect2]])) - s_pc2,
      (d[[outcome]] - mean(d[[outcome]])) *
        (d[[detect1]] - mean(d[[detect1]])) - s_yc1
    )

    # 학교별 영향함수 합산: 같은 학교 학생들의 의존성을 반영합니다.
    U_school <- rowsum(psi, group = cluster_id, reorder = FALSE)
    V_cov <- crossprod(U_school) / (N^2)

    V_cov <- V_cov * (J / (J - 1))

    gradient <- c(s_yc2, s_pc1, -s_yc1, -s_pc2)
    variance <- as.numeric(t(gradient) %*% V_cov %*% gradient)
    se <- sqrt(max(variance, 0))

    df <- J - 1
    if (!is.finite(se) || se <= 0) {
      statistic <- NA_real_
      p_value <- NA_real_
    } else {
      statistic <- tau / se
      p_value <- 2 * pt(abs(statistic), df = df, lower.tail = FALSE)
    }

    out[[j]] <- tibble(
      group_value = g, n = N, schools = J,
      tetrad = tau, se_cluster = se,
      statistic = statistic, df = df, p_raw = p_value
    )
  }

  bind_rows(out)
}

# 세 탐지변수의 세 쌍을 처치집단과 비교집단에서 각각 검정합니다. 다중검정 보정은 적용하지 않습니다.
run_cli_tests <- function(data) {
  compass <- c("economic", "openclass", "books")
  compass_labels <- c(economic = "경제적 타격",
                      openclass = "공개수업 참여",
                      books = "책 보유량")
  pairs <- list(c("economic", "openclass"),
                c("openclass", "books"),
                c("books", "economic"))

  result <- map_dfr(pairs, function(pair) {
    test_tetrad_cluster(
      data = data, outcome = "mat3", pre = "mat1",
      detect1 = pair[1], detect2 = pair[2],
      group = "T", cluster = "SCHID"
    ) %>%
      mutate(
        탐지변수_1 = unname(compass_labels[pair[1]]),
        탐지변수_2 = unname(compass_labels[pair[2]]),
        집단 = if_else(group_value == 1, "처치집단", "비교집단")
      )
  })

  result %>%
    select(탐지변수_1, 탐지변수_2, 집단, p_raw) %>%
    pivot_wider(names_from = 집단, values_from = p_raw) %>%
    rename(
      처치집단_p값 = 처치집단,
      비교집단_p값 = 비교집단
    )
}

# ---------------------------------------------------------------------
# 4. aDID 추정: 2026b 영향함수 기반 학교 군집강건 델타 방법
# ---------------------------------------------------------------------
fit_adid_cluster <- function(data, compass,
                             pre = "mat1", post = "mat3",
                             treatment = "T", cluster = "SCHID") {
  vars <- c(pre, post, treatment, compass, cluster)
  d <- data %>% select(all_of(vars)) %>% drop_na()
  n <- nrow(d)
  g <- as.numeric(d[[treatment]])
  if (!all(g %in% c(0, 1)) || length(unique(g)) != 2) {
    stop("처치변수는 두 집단이 모두 존재하는 0/1 변수여야 합니다.")
  }
  cluster_id <- as.factor(d[[cluster]])
  J <- nlevels(cluster_id)
  if (J < 2) stop("군집강건 추론을 위해서는 최소 2개 학교가 필요합니다.")

  y_pre <- as.numeric(d[[pre]])
  y_post <- as.numeric(d[[post]])
  cvar <- as.numeric(d[[compass]])
  X <- cbind(Intercept = 1, compass = cvar, treat = g)

  # OLS 계수의 영향함수: A = X'X/n, IF_i = e_i X_i A^{-1}
  ols_if <- function(y, X) {
    fit <- lm.fit(x = X, y = y)
    if (any(!is.finite(fit$coefficients))) {
      stop("OLS 계수 추정에 실패했습니다. 설명변수의 선형종속성을 확인하십시오.")
    }
    A <- crossprod(X) / nrow(X)
    A_inv <- solve(A)
    IF <- sweep(X, 1, fit$residuals, FUN = "*") %*% t(A_inv)
    colnames(IF) <- colnames(X)
    list(beta = fit$coefficients, IF = IF)
  }

  # 집단 평균의 영향함수
  group_mean_if <- function(y, g, target) {
    indicator <- as.numeric(g == target)
    proportion <- mean(indicator)
    if (proportion <= 0) stop("처치집단 또는 비교집단이 비어 있습니다.")
    mu <- mean(y[indicator == 1])
    IF <- indicator / proportion * (y - mu)
    list(mean = mu, IF = IF)
  }

  fit_pre <- ols_if(y_pre, X)
  fit_post <- ols_if(y_post, X)
  mu_post_1 <- group_mean_if(y_post, g, 1)
  mu_post_0 <- group_mean_if(y_post, g, 0)
  mu_pre_1 <- group_mean_if(y_pre, g, 1)
  mu_pre_0 <- group_mean_if(y_pre, g, 0)

  theta <- c(
    b_post = unname(fit_post$beta["compass"]),
    b_pre = unname(fit_pre$beta["compass"]),
    mu_post_1 = mu_post_1$mean,
    mu_post_0 = mu_post_0$mean,
    mu_pre_1 = mu_pre_1$mean,
    mu_pre_0 = mu_pre_0$mean
  )

  if (!is.finite(theta["b_pre"]) ||
      abs(theta["b_pre"]) < sqrt(.Machine$double.eps)) {
    stop("사전검사에서 탐지변수 회귀계수가 0에 가깝습니다: ", compass)
  }

  # 기본 모수별 학생 영향함수
  IF <- cbind(
    b_post = fit_post$IF[, "compass"],
    b_pre = fit_pre$IF[, "compass"],
    mu_post_1 = mu_post_1$IF,
    mu_post_0 = mu_post_0$IF,
    mu_pre_1 = mu_pre_1$IF,
    mu_pre_0 = mu_pre_0$IF
  )

  # 학교별 영향함수 합산 후 군집강건 분산-공분산 행렬 계산
  IF_school <- rowsum(IF, group = cluster_id, reorder = FALSE)
  V_theta <- crossprod(as.matrix(IF_school)) / (n^2)

  correction <- (J / (J - 1)) * ((n - 1) / (n - ncol(X)))
  V_theta <- correction * V_theta

  b_post <- unname(theta["b_post"])
  b_pre <- unname(theta["b_pre"])
  delta <- b_post / b_pre
  pre_gap <- theta["mu_pre_1"] - theta["mu_pre_0"]
  estimate <- (theta["mu_post_1"] - theta["mu_post_0"]) - delta * pre_gap

  # aDID 추정량의 델타 방법 기울기
  gradient <- c(
    b_post = -pre_gap / b_pre,
    b_pre = b_post * pre_gap / (b_pre^2),
    mu_post_1 = 1,
    mu_post_0 = -1,
    mu_pre_1 = -delta,
    mu_pre_0 = delta
  )

  variance <- as.numeric(t(gradient) %*% V_theta %*% gradient)
  se <- sqrt(max(variance, 0))
  if (!is.finite(se) || se <= 0) stop("aDID 표준오차 계산에 실패했습니다: ", compass)

  df <- J - 1
  statistic <- estimate / se
  p_value <- 2 * pt(abs(statistic), df = df, lower.tail = FALSE)
  critical <- qt(.975, df = df)

  tibble(
    model = paste0("aDID: ", compass),
    estimate = estimate,
    se = se,
    ci_low = estimate - critical * se,
    ci_high = estimate + critical * se,
    p_value = p_value,
    n = n,
    schools = J,
    df = df,
    adjustment_coef = delta
  )
}

# ---------------------------------------------------------------------
# 5. ANCOVA 및 DID: 학교 군집강건 추론
# ---------------------------------------------------------------------
fit_cluster_ols <- function(data, formula, term,
                            cluster = "SCHID", model_name = "OLS") {
  d0 <- as.data.frame(data)
  mf0 <- model.frame(formula, data = d0, na.action = na.pass)
  keep <- complete.cases(mf0) & !is.na(d0[[cluster]])
  d <- d0[keep, , drop = FALSE]
  mf <- model.frame(formula, data = d, na.action = na.fail)
  y <- model.response(mf)
  X <- model.matrix(terms(formula), data = mf)
  fit <- lm.fit(X, y)
  V <- cluster_vcov(X, fit$residuals, d[[cluster]])

  idx <- which(colnames(X) == term)
  if (length(idx) != 1) stop("요청한 회귀계수를 찾을 수 없습니다: ", term)
  estimate <- fit$coefficients[idx]
  se <- sqrt(V[idx, idx])
  G <- n_distinct(d[[cluster]])
  df <- G - 1
  t_value <- estimate / se
  p_value <- 2 * pt(abs(t_value), df = df, lower.tail = FALSE)
  critical <- qt(.975, df = df)

  tibble(model = model_name,
         estimate = estimate,
         se = se,
         ci_low = estimate - critical * se,
         ci_high = estimate + critical * se,
         p_value = p_value,
         n = length(y),
         schools = G,
         df = df)
}

# 사전점수의 집단 내 통합 표준편차(표준화 추정치 산출용)
pooled_pretest_sd <- function(data, outcome = "mat1", treatment = "T") {
  z <- data %>% group_by(.data[[treatment]]) %>%
    summarise(n = n(), variance = var(.data[[outcome]]), .groups = "drop")
  sqrt(sum((z$n - 1) * z$variance) / (sum(z$n) - nrow(z)))
}

# 하나의 표본에서 aDID 3개와 ANCOVA, DID를 실행합니다.
run_effect_models <- function(data) {
  compass_names <- c("economic", "openclass", "books")
  compass_labels <- c(economic = "aDID: 경제적 타격",
                      openclass = "aDID: 공개수업 참여",
                      books = "aDID: 책 보유량")

  adid <- map_dfr(compass_names, function(v) {
    fit_adid_cluster(data, compass = v) %>%
      mutate(model = unname(compass_labels[v]))
  })

  ancova <- fit_cluster_ols(
    data, mat3 ~ mat1 + T, term = "T", model_name = "ANCOVA"
  )
  d2 <- data %>% mutate(gain = mat3 - mat1)
  did <- fit_cluster_ols(
    d2, gain ~ T, term = "T", model_name = "DID"
  )

  bind_rows(adid, ancova, did) %>%
    mutate(
      pretest_sd = pooled_pretest_sd(data),
      standardized_estimate = estimate / pretest_sd
    ) %>%
    select(model, estimate, se, ci_low, ci_high,
           p_value, standardized_estimate, n, schools, df)
}

# ---------------------------------------------------------------------
# 6. 분석 실행: 표 1~3 생성
# ---------------------------------------------------------------------
cat("\n[1] 원자료 연결 및 분석 표본 구성\n")
prepared <- prepare_analysis_data()
main_data <- prepared$main

# 표 1: 집단별 사전·사후점수 및 차이점수 기술통계
table1 <- main_data %>%
  mutate(gain = mat3 - mat1) %>%
  group_by(T) %>%
  summarise(
    schools = n_distinct(SCHID),
    students = n(),
    pre_mean = mean(mat1),
    pre_sd = sd(mat1),
    post_mean = mean(mat3),
    post_sd = sd(mat3),
    gain_mean = mean(gain),
    gain_sd = sd(gain),
    .groups = "drop"
  ) %>%
  mutate(group = if_else(T == 1, "처치집단", "비교집단")) %>%
  arrange(match(group, c("처치집단", "비교집단"))) %>%
  select(group, everything(), -T)

cat("\n[2] 표 1. 집단별 사전·사후점수 기술통계\n")
print(table1)
write_excel_csv(table1, file.path(OUTPUT_DIR, "table1_descriptives.csv"))

cat("\n[3] 표 2. 조건부 지역 독립성 검정\n")
cli_results <- run_cli_tests(main_data)
print(cli_results)
write_excel_csv(cli_results, file.path(OUTPUT_DIR, "table2_CLI_cluster_robust.csv"))

cat("\n[4] 표 3. aDID, ANCOVA, DID 효과 추정 결과\n")
main_results <- run_effect_models(main_data)
print(main_results)
write_excel_csv(main_results, file.path(OUTPUT_DIR, "table3_primary_results.csv"))

cat("\n분석이 완료되었습니다. output 폴더의 표 1~3을 확인하십시오.\n")
