# 지정학적 공급망 위험에 대한 누진형 파라메트릭 보험
# 공모전 최종 보고서를 바탕으로 사후 재구현한 코드

rm(list = ls())


# 1. 필요 패키지 설치 및 불러오기 --------------------------------------------

if (!require("httr")) install.packages("httr")
if (!require("readxl")) install.packages("readxl")
if (!require("countrycode")) install.packages("countrycode")
if (!require("dplyr")) install.packages("dplyr")

library(httr)
library(readxl)
library(countrycode)
library(dplyr)


# 2. 원천 데이터 다운로드 ----------------------------------------------------

cat("====================================================\n")
cat("           1단계: 원천 데이터 다운로드               \n")
cat("====================================================\n")


# Damodaran 국가위험 프리미엄 (CRP)

cat("1/3 Damodaran 다운로드 중...\n")

damodaran_url <- "https://pages.stern.nyu.edu/~adamodar/pc/datasets/ctryprem.xlsx"

if (!file.exists("ctryprem.xlsx")) {
  response <- GET(damodaran_url,
                  write_disk("ctryprem.xlsx", overwrite = TRUE))
  
  stop_for_status(response)
}

crp_raw <- read_excel("ctryprem.xlsx",
                      sheet = "ERPs by country",
                      skip = 7)


# World Bank 정치적 안정성 지표 (WGI)

cat("2/3 World Bank WGI 다운로드 중...\n")

wgi_url <- "https://databank.worldbank.org/data/download/WGI_CSV.zip"

response <- GET(wgi_url,
                write_disk("WGI_CSV.zip", overwrite = TRUE))

stop_for_status(response)

unzip("WGI_CSV.zip", exdir = "./wgi_temp", overwrite = TRUE)


# WGI 폴더 내 CSV 중 가장 용량이 큰 파일 선택

all_wgi <- list.files("./wgi_temp",
                      pattern = "\\.csv$",
                      recursive = TRUE,
                      full.names = TRUE)

if (length(all_wgi) == 0) {
  stop("WGI CSV 파일이 존재하지 않습니다.")
}

file_info <- file.info(all_wgi)

wgi_target <- row.names(file_info[which.max(file_info$size), ])

wgi_raw <- read.csv(wgi_target,
                    stringsAsFactors = FALSE,
                    check.names = FALSE)


# UCDP GED 26.1 분쟁 데이터

cat("3/3 UCDP 분쟁 데이터 다운로드 중...\n")

ucdp_url <- "https://ucdp.uu.se/downloads/ged/ged261-csv.zip"

if (!file.exists("UCDP_261.zip")) {
  response <- GET(ucdp_url,
                  write_disk("UCDP_261.zip", overwrite = TRUE))
  
  stop_for_status(response)
}

unzip("UCDP_261.zip", exdir = "./ucdp_261", overwrite = TRUE)

all_ucdp <- list.files("./ucdp_261",
                       pattern = "\\.csv$",
                       recursive = TRUE,
                       full.names = TRUE)

if (length(all_ucdp) == 0) {
  stop("UCDP CSV 파일이 존재하지 않습니다.")
}

file_info <- file.info(all_ucdp)

ucdp_target <- row.names(file_info[which.max(file_info$size), ])

ucdp_raw <- read.csv(ucdp_target, stringsAsFactors = FALSE)


cat("\n원천 데이터 로드 완료\n")
cat("CRP 데이터 행 수 :", nrow(crp_raw), "\n")
cat("WGI 데이터 행 수 :", nrow(wgi_raw), "\n")
cat("UCDP 데이터 행 수:", nrow(ucdp_raw), "\n\n")


# 3. 데이터 전처리 및 ISO3 국가코드 변환 --------------------------------------

cat("====================================================\n")
cat("           2단계: 데이터 전처리 및 통합              \n")
cat("====================================================\n")


# 3-1. CRP 데이터 전처리

# 국가명과 Country Risk Premium 열 탐색

crp_country_col <- grep("^Country$", names(crp_raw),
                        ignore.case = TRUE, value = TRUE)

crp_value_col <- grep("Country Risk Premium", names(crp_raw),
                      ignore.case = TRUE, value = TRUE)

if (length(crp_country_col) == 0 ||
    length(crp_value_col) == 0) {
  
  print(names(crp_raw))
  stop("CRP 국가명 또는 위험 프리미엄 열을 확인하세요.")
}


crp_df <- data.frame(
  ISO3 = suppressWarnings(
    countrycode(crp_raw[[crp_country_col[1]]],
                origin = "country.name",
                destination = "iso3c")
  ),
  
  CRP_val = as.numeric(
    gsub("%", "", crp_raw[[crp_value_col[1]]])
  )
)


crp_df <- crp_df %>%
  filter(!is.na(ISO3), !is.na(CRP_val)) %>%
  distinct()

if (anyDuplicated(crp_df$ISO3)) {
  stop("CRP 국가코드 중복 확인 필요")
}


# 3-2. WGI 데이터 전처리

# 정치적 안정성 지표의 2024년 추정치 사용

wgi_year <- "2024"

wgi_pv <- wgi_raw %>%
  filter(indicator_code == "GOV_WGI_PV.EST")


# ISO3 국가코드 및 정치적 안정성 추정치 추출

wgi_df <- data.frame(
  ISO3 = wgi_pv$country_code,
  WGI_val = as.numeric(wgi_pv[[wgi_year]])
)


# 결측값 제거

wgi_df <- wgi_df %>%
  filter(!is.na(ISO3), !is.na(WGI_val)) %>%
  distinct()


# 전처리 결과 확인

cat("\nWGI 유효 국가 수:", nrow(wgi_df), "개국\n")

head(wgi_df)


# 브라질, 호주, 캐나다의 정치적 안정성 지표 확인

print(wgi_df %>%
        filter(ISO3 %in% c("BRA", "AUS", "CAN")))

# 3-3. UCDP 데이터 전처리

# 국가명을 ISO3 국가코드로 변환

ucdp_raw$ISO3 <- suppressWarnings(
  countrycode(ucdp_raw$country,
              origin = "country.name",
              destination = "iso3c")
)


# 최근 5개년 분쟁 데이터 추출

ucdp_recent <- ucdp_raw %>%
  filter(year >= 2021, year <= 2025)

if (!all(2021:2025 %in% ucdp_recent$year)) {
  stop("UCDP 데이터의 분석 연도를 확인하세요.")
}


# 국가코드가 매칭되지 않은 국가 확인

cat("\nUCDP 국가코드 미매칭 국가:\n")

print(unique(
  ucdp_recent$country[is.na(ucdp_recent$ISO3)]
))


# 국가별 최근 5년간 연평균 분쟁 사망자 수

ucdp_df <- ucdp_recent %>%
  filter(!is.na(ISO3)) %>%
  group_by(ISO3) %>%
  summarise(
    deaths_5yr_avg = sum(best, na.rm = TRUE) / 5,
    .groups = "drop"
  )


# 3-4. ISO3 국가코드를 기준으로 데이터 통합

# CRP와 WGI가 모두 존재하는 국가를 분석 대상으로 선정
# UCDP에서 분쟁 기록이 없는 국가는 사망자 수를 0으로 처리

full_analysis_df <- crp_df %>%
  inner_join(wgi_df, by = "ISO3") %>%
  left_join(ucdp_df, by = "ISO3")


full_analysis_df$deaths_5yr_avg[
  is.na(full_analysis_df$deaths_5yr_avg)
] <- 0


# 분쟁 사망자 수의 편차를 완화하기 위한 로그변환

full_analysis_df$log_ucdp <- log(
  full_analysis_df$deaths_5yr_avg + 1
)


cat("\nCRP 유효 국가 수 :", nrow(crp_df), "개국\n")
cat("WGI 유효 국가 수 :", nrow(wgi_df), "개국\n")
cat("UCDP 분쟁 국가 수:", nrow(ucdp_df), "개국\n")
cat("최종 분석 국가 수:", nrow(full_analysis_df), "개국\n")


# 4. Min-Max 정규화 -----------------------------------------------------------

cat("\n====================================================\n")
cat("           3단계: 위험지표 정규화                    \n")
cat("====================================================\n")


min_max_norm <- function(x) {
  
  if (max(x) == min(x)) {
    stop("정규화 대상 지표의 분산이 0입니다.")
  }
  
  return((x - min(x)) / (max(x) - min(x)))
}


# CRP는 값이 높을수록 위험도가 높음

full_analysis_df$Z_CRP <- min_max_norm(
  full_analysis_df$CRP_val
)


# WGI는 값이 높을수록 정치적으로 안정적이므로 역방향 정규화

full_analysis_df$Z_WGI <- 1 - min_max_norm(
  full_analysis_df$WGI_val
)


# UCDP는 분쟁 사망자 수가 많을수록 위험도가 높음

full_analysis_df$Z_UCDP <- min_max_norm(
  full_analysis_df$log_ucdp
)


cat("정규화 완료\n")

print(head(full_analysis_df))


# 5. CRITIC 가중치 및 국가별 위험점수 산출 ------------------------------------

cat("\n====================================================\n")
cat("           4단계: CRITIC 가중치 산출                 \n")
cat("====================================================\n")


norm_matrix <- as.matrix(
  full_analysis_df[, c("Z_CRP", "Z_WGI", "Z_UCDP")]
)


# 각 위험지표의 표준편차 계산

std_devs <- apply(norm_matrix, 2, sd)


# 위험지표 간 상관계수 계산

cor_matrix <- cor(norm_matrix)


# 지표별 정보량 계산
# 표준편차가 크고 다른 지표와 상관관계가 낮을수록 정보량이 증가

C_j <- std_devs * colSums(1 - cor_matrix)


# 정보량을 기준으로 가중치 산출

weights <- C_j / sum(C_j)

if (any(!is.finite(weights))) {
  stop("CRITIC 가중치 계산 오류")
}


cat("\n위험지표별 표준편차\n")
print(std_devs)

cat("\n위험지표 간 상관계수\n")
print(round(cor_matrix, 4))

cat("\nCRITIC 가중치 (%)\n")
print(round(weights * 100, 2))


# 정규화된 위험지표에 CRITIC 가중치를 적용하여 위험점수 산출

full_analysis_df$Risk_Score <- as.vector(
  norm_matrix %*% weights
) * 100


# 전체 국가 평균 위험점수

S_mean <- mean(full_analysis_df$Risk_Score)

if (!is.finite(S_mean) || S_mean <= 0) {
  stop("전체 국가 평균 위험점수 계산 오류")
}

cat("\n전체 국가 평균 위험점수:",
    round(S_mean, 4), "점\n")


# 국가별 위험점수 내림차순 정렬

full_analysis_df <- full_analysis_df %>%
  arrange(desc(Risk_Score))


cat("\n위험점수 상위 10개국\n")

print(head(
  full_analysis_df[, c("ISO3", "Risk_Score")], 10
))


# 6. 국가별 위험상대도 및 사고빈도 산출 ---------------------------------------

cat("\n====================================================\n")
cat("           5단계: 국가별 사고빈도 산출               \n")
cat("====================================================\n")


# 보고서의 H기업 주요 원자재 수입 노선별 기초자료

hyundai_pipeline <- data.frame(
  
  ISO3 = c("BRA", "AUS", "CAN"),
  
  국가명 = c("브라질", "호주", "캐나다"),
  
  선박당가액 = c(300, 200, 250) * 10^8,
  
  출항주기 = c(10, 5, 8),
  
  차단기간 = c(45, 20, 25)
)


# 국가별 위험점수 결합

hyundai_pipeline <- hyundai_pipeline %>%
  left_join(
    full_analysis_df[, c("ISO3", "Risk_Score")],
    by = "ISO3"
  )


if (anyNA(hyundai_pipeline$Risk_Score)) {
  
  print(hyundai_pipeline)
  stop("대상 국가의 위험점수를 확인하세요.")
}


# 전체 국가 평균 위험점수 대비 위험상대도 계산

hyundai_pipeline$Risk_Relativity <-
  hyundai_pipeline$Risk_Score / S_mean


# 기준 연간 사고빈도 1.5% 적용
# 실제 사고통계로 추정한 값이 아닌 모형 적용을 위한 가정값

base_freq <- 0.015

hyundai_pipeline$사고빈도 <-
  base_freq * hyundai_pipeline$Risk_Relativity


cat("\n국가별 위험점수 및 사고빈도\n")

print(data.frame(
  국가 = hyundai_pipeline$국가명,
  위험점수 = round(hyundai_pipeline$Risk_Score, 4),
  위험상대도 = round(hyundai_pipeline$Risk_Relativity, 4),
  사고빈도_pct = round(hyundai_pipeline$사고빈도 * 100, 4)
))


# 7. 누진형 지급함수 및 사고당 지급보험금 산출 --------------------------------

cat("\n====================================================\n")
cat("           6단계: 누진형 지급보험금 산출             \n")
cat("====================================================\n")


# 공급망 차단이 장기화될수록 재고 소진 및 대체조달비용,
# 생산차질 등의 위험이 증가하는 것을 반영한 누진형 지급함수

# d는 개별 선박의 지연기간이 아닌
# 공급망 차단 시작 이후 해당 선박의 정기 출항시점까지의 경과일


loss_rate <- function(d) {
  
  if (d <= 5) {
    
    return(0)
    
  } else if (d <= 15) {
    
    return(0.12)
    
  } else if (d <= 30) {
    
    return(0.18)
    
  } else {
    
    return(0.25)
  }
}


# 차단기간 동안 영향을 받는 선박 수 계산

hyundai_pipeline$지연척수 <- floor(
  hyundai_pipeline$차단기간 /
    hyundai_pipeline$출항주기
)


hyundai_pipeline$지급보험금 <- 0


# 노선별 사고 1회당 총 지급보험금 계산

for (i in 1:nrow(hyundai_pipeline)) {
  
  N <- hyundai_pipeline$지연척수[i]
  
  T_i <- hyundai_pipeline$출항주기[i]
  
  V <- hyundai_pipeline$선박당가액[i]
  
  
  # 각 선박의 정기 출항시점까지의 경과일
  
  d <- seq_len(N) * T_i
  
  
  # 선박별 누진 지급률 계산
  
  rate <- numeric(N)
  
  for (n in seq_len(N)) {
    
    rate[n] <- loss_rate(d[n])
  }
  
  
  # 선박별 지급보험금
  
  payment <- V * rate
  
  
  # 사고 1회당 총 지급보험금
  
  hyundai_pipeline$지급보험금[i] <- sum(payment)
  
  
  cat("\n", hyundai_pipeline$국가명[i],
      " 선박별 지급보험금\n", sep = "")
  
  print(data.frame(
    
    선박번호 = seq_len(N),
    
    차단경과일 = d,
    
    지급률_pct = rate * 100,
    
    지급보험금_억원 = payment / 10^8
  ))
  
  
  cat("사고 1회당 총 지급보험금:",
      sum(payment) / 10^8, "억 원\n")
}


# 8. 실제 원천 데이터 기준 순보험료 산출 --------------------------------------

cat("\n====================================================\n")
cat("           7단계: 연간 순보험료 산출                 \n")
cat("====================================================\n")


# 순보험료 = 연간 사고빈도 × 사고 1회당 지급보험금

hyundai_pipeline$순보험료 <- round(
  hyundai_pipeline$사고빈도 *
    hyundai_pipeline$지급보험금
)


# 3개 노선의 통합 순보험료

total_premium <- sum(hyundai_pipeline$순보험료)


# 노선별 순보험료 비중

hyundai_pipeline$보험료비중 <-
  hyundai_pipeline$순보험료 / total_premium * 100


result_df <- data.frame(
  
  국가 = hyundai_pipeline$국가명,
  
  위험점수 = round(hyundai_pipeline$Risk_Score, 4),
  
  사고빈도_pct = round(hyundai_pipeline$사고빈도 * 100, 4),
  
  지연척수 = hyundai_pipeline$지연척수,
  
  지급보험금_억원 = hyundai_pipeline$지급보험금 / 10^8,
  
  순보험료_원 = format(
    hyundai_pipeline$순보험료,
    big.mark = ",",
    scientific = FALSE
  ),
  
  보험료비중_pct = round(hyundai_pipeline$보험료비중, 2)
)


cat("\n실제 원천 데이터 기준 노선별 순보험료\n")

print(result_df)


cat("\n실제 데이터 기준 총 순보험료:",
    format(total_premium,
           big.mark = ",",
           scientific = FALSE), "원\n")

cat("억 원 단위:",
    round(total_premium / 10^8, 5), "억 원\n")


# 9. 결과 시각화 ------------------------------------------------------------


# CRITIC 가중치

barplot(
  
  weights * 100,
  
  names.arg = c("CRP", "WGI", "UCDP"),
  
  main = "CRITIC Weights",
  
  ylab = "Weight (%)",
  
  col = "steelblue",
  
  ylim = c(0, max(weights * 100) * 1.2)
)


# 국가별 위험점수

barplot(
  
  hyundai_pipeline$Risk_Score,
  
  names.arg = hyundai_pipeline$국가명,
  
  main = "Country Risk Score",
  
  ylab = "Risk Score",
  
  col = "steelblue",
  
  ylim = c(0, 100)
)


# 실제 원천 데이터 기준 노선별 순보험료

barplot(
  
  hyundai_pipeline$순보험료 / 10^8,
  
  names.arg = hyundai_pipeline$국가명,
  
  main = "노선별 연간 순보험료",
  
  ylab = "순보험료 (억원)",
  
  col = "steelblue"
)
