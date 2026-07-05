# =============================================================
# 베스킨라빈스(베라) 데이터 분석 스크립트
# - 그래프 1: 베라 지수 = 매출원가 / 소비자물가 * 검색량 (2017~2025)
# - 그래프 2: 연도별 평균 기온 (기상청, 2017~2025)
# =============================================================

# 사용자 라이브러리 경로 보장 (Program Files 권한 문제 회피) -----------------
user_lib <- Sys.getenv("R_LIBS_USER")
if (!nzchar(user_lib)) {
  user_lib <- file.path(Sys.getenv("LOCALAPPDATA"),
                        "R", "win-library",
                        paste(R.version$major,
                              strsplit(R.version$minor, "\\.")[[1]][1],
                              sep = "."))
}
if (!dir.exists(user_lib)) dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(user_lib, .libPaths()))

# 필요 패키지 자동 설치 및 로드 ------------------------------------------------
required_pkgs <- c("ggplot2", "patchwork", "scales", "showtext", "sysfonts")
for (pkg in required_pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, lib = user_lib,
                     repos = "https://cloud.r-project.org")
  }
}

library(ggplot2)
library(patchwork)
library(scales)
library(showtext)
library(sysfonts)

# 한글 폰트 설정 (Windows) -----------------------------------------------------
tryCatch({
  font_add(family = "MalgunGothic", regular = "C:/Windows/Fonts/malgun.ttf")
  showtext_auto()
  base_family <- "MalgunGothic"
}, error = function(e) {
  base_family <<- ""
})

# 데이터 정의 ------------------------------------------------------------------
# 출처 1) "베스킨라비스 년간 매출 원가와 아이스크림 소비자 물가.xlsx"
sales <- data.frame(
  year       = 2016:2025,
  cost       = c(233342211542, 236406895747, 254526651839, 281491535186,
                 295195038330, 346046067651, 394053411108, 367648393765,
                 358201758833, 363534126266),
  cpi_icecream = c(95.783, 97.645, 99.086, 99.466,
                   100.000, 102.500, 107.720, 111.590,
                   114.180, 116.610)
)

# 출처 2) "베스킨라빈스 검색량 아이스크림 검색량 을 매일 측정한 것을
#          1년단위로 모두 더한 값.xlsx"  (2017년부터 시작)
search_df <- data.frame(
  year   = 2017:2025,
  search = c(12474.87, 12472.69, 13603.94, 14561.65,
             15121.61, 17566.09, 18949.98, 19315.96, 16968.40)
)

# 출처 3) "기상청 공식 발표 자료를 바탕으로 정리한 연도별 평균 기온.xlsx"
temp_df <- data.frame(
  year     = 2017:2025,
  avg_temp = c(13.1, 13.0, 13.5, 13.2, 13.3, 12.9, 13.7, 14.5, 13.7)
)

# 데이터 병합 (2016년 검색량/기온은 NA) ----------------------------------------
df <- merge(sales, search_df, by = "year", all.x = TRUE)
df <- merge(df, temp_df, by = "year", all.x = TRUE)

# 베라 지수 계산: 매출원가 / 소비자물가 * 검색량 ------------------------------
df$bera_index <- with(df, cost / cpi_icecream * search)

print(df)

# 공통 테마 --------------------------------------------------------------------
theme_bera <- theme_minimal(base_family = base_family) +
  theme(
    plot.title    = element_text(face = "bold", size = 14, hjust = 0.5),
    axis.title    = element_text(size = 11),
    axis.text     = element_text(size = 10),
    panel.grid.minor = element_blank()
  )

x_breaks <- 2017:2025

# 그래프 1: 베라 지수 ----------------------------------------------------------
p_bera <- ggplot(df[!is.na(df$bera_index), ], aes(x = year, y = bera_index)) +
  geom_line(color = "#FF9800", linewidth = 1.2) +
  geom_point(color = "#FF9800", size = 2.8) +
  scale_x_continuous(breaks = x_breaks) +
  scale_y_continuous(labels = label_number(scale = 1e-9, suffix = "B")) +
  labs(title = "베라 지수 (매출원가 / 소비자물가 × 검색량)",
       x = "연도", y = "베라 지수") +
  theme_bera

# 그래프 2: 연도별 평균 기온 ---------------------------------------------------
p_temp <- ggplot(df[!is.na(df$avg_temp), ], aes(x = year, y = avg_temp)) +
  geom_line(color = "#E53935", linewidth = 1.2) +
  geom_point(color = "#E53935", size = 2.8) +
  scale_x_continuous(breaks = x_breaks) +
  labs(title = "연도별 평균 기온 (기상청)",
       x = "연도", y = "평균 기온 (°C)") +
  theme_bera

# 두 그래프 나란히 출력 + 듀얼 축 비교 그래프 추가 -----------------------------
# 듀얼 y축: 베라 지수와 평균 기온을 한 그래프에 겹쳐 비교
df_dual <- df[!is.na(df$bera_index) & !is.na(df$avg_temp), ]
bera_min <- min(df_dual$bera_index)
bera_max <- max(df_dual$bera_index)
temp_min <- min(df_dual$avg_temp)
temp_max <- max(df_dual$avg_temp)
scale_a  <- (bera_max - bera_min) / (temp_max - temp_min)
scale_b  <- bera_min - temp_min * scale_a

# 상관계수 계산 (Pearson, Spearman)
cor_pearson  <- cor(df_dual$bera_index, df_dual$avg_temp,
                    method = "pearson")
cor_spearman <- cor(df_dual$bera_index, df_dual$avg_temp,
                    method = "spearman")
cor_test     <- cor.test(df_dual$bera_index, df_dual$avg_temp,
                         method = "pearson")
cor_label <- sprintf(
  "Pearson r = %.3f (p = %.3f)\nSpearman ρ = %.3f\nn = %d",
  cor_pearson, cor_test$p.value, cor_spearman, nrow(df_dual)
)

cat("\n[상관계수]\n")
cat(cor_label, "\n")

p_overlay <- ggplot(df_dual, aes(x = year)) +
  geom_line(aes(y = bera_index, color = "베라 지수"), linewidth = 1.2) +
  geom_point(aes(y = bera_index, color = "베라 지수"), size = 2.8) +
  geom_line(aes(y = avg_temp * scale_a + scale_b,
                color = "평균 기온"), linewidth = 1.2, linetype = "dashed") +
  geom_point(aes(y = avg_temp * scale_a + scale_b,
                 color = "평균 기온"), size = 2.8, shape = 17) +
  annotate("label",
           x = max(df_dual$year), y = bera_min,
           hjust = 1, vjust = 0,
           label = cor_label,
           family = base_family,
           size = 3.8, fill = "#FFF8E1",
           color = "#212121") +
  scale_x_continuous(breaks = x_breaks) +
  scale_y_continuous(
    name   = "베라 지수",
    labels = label_number(scale = 1e-9, suffix = "B"),
    sec.axis = sec_axis(~ (. - scale_b) / scale_a,
                        name = "평균 기온 (°C)")
  ) +
  scale_color_manual(values = c("베라 지수" = "#FF9800",
                                "평균 기온" = "#E53935")) +
  labs(title = "베라 지수 vs 연도별 평균 기온", x = "연도", color = NULL) +
  theme_bera +
  theme(legend.position = "top")

combined <- (p_bera | p_temp) / p_overlay +
  plot_annotation(
    title = "베라 지수와 연도별 평균 기온 (2017~2025)",
    theme = theme(plot.title = element_text(
      face = "bold", size = 16, hjust = 0.5, family = base_family))
  )

print(combined)

# PNG로도 저장 (스크립트가 위치한 폴더에) -------------------------------------
get_script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg) > 0) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1]))))
  }
  this_file <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(this_file)) return(dirname(normalizePath(this_file)))
  getwd()
}

out_path <- file.path(get_script_dir(), "bera_plots.png")
ggsave(out_path, combined, width = 12, height = 8, dpi = 150)
cat("저장 위치:", out_path, "\n")

cat("\n[완료] 베라 지수 + 평균 기온 그래프를 bera_plots.png로 저장했습니다.\n")
