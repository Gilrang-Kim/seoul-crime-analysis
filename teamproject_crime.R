# ================================================
# 서울특별시 경찰서별 5대 범죄 발생·검거 현황 분석
# ================================================

library(ggplot2)
theme_set(theme_gray(base_family = "AppleGothic"))

# =========================================================
# 1. 데이터 불러오기 및 기본 탐색(crime 변수에 데이터 저장)
# =========================================================
crime <- read.csv("경찰청 서울특별시경찰청_경찰서별 5대범죄 발생 검거 현황_20241231.csv", fileEncoding = "CP949")

# == 기본 구조 확인 == 
str(crime) # 데이터 구조 확인(열이 몇 개인지, 각 열 타입이 뭔지)
head(crime) # 데이터 앞 부분 맛보기
dim(crime) # 행, 열 개수 

# == 고유값 확인(열에 있는 값을 중복 없이 확인) == 
unique(crime$구분)      # 경찰서 31개
unique(crime$죄종)      # 살인, 강도, 강간/추행, 절도, 폭력, 강간
unique(crime$발생검거)  # 발생 / 검거

# == 결측치 확인 == 
sum(is.na(crime)) # 결측치 0개(따로 결측치를 처리할 필요 없음)

# == 죄종 통일 == 
# 일부 경찰서는 '강간', 나머지는 '강간,추행' 으로 기재됨 -> '강간, 추행'으로 통일
crime$죄종 <- ifelse(crime$죄종 == "강간", "강간,추행", crime$죄종)


# ===========================================================
# 2. 발생 / 검거 데이터 분리(나중에 그래프 비교 분석 시 필요)
# ===========================================================
df_발생 <- subset(crime, crime$발생검거 == "발생")
df_검거 <- subset(crime, crime$발생검거 == "검거")


# ============================
# 3. 죄종별 서울 전체 발생건수
# ============================
# == 죄종별로 묶어서 건수 합계 구하기 == 
죄종별 <- aggregate(df_발생[, "건수"], by = list(죄종 = df_발생$죄종), FUN = sum)
# 두 번째 열 이름을 '발생건수'로 바꾸기
names(죄종별)[2] <- "발생건수"
# 발생건수 기준 내림차순으로 정렬
죄종별 <- 죄종별[order(-죄종별$발생건수), ]
# 데이터 출력
죄종별

# == 그래프 출력 == 
ggplot(죄종별, aes(x = reorder(죄종, 발생건수), y = 발생건수)) + # reorder()로 발생건수 순서대로 정렬 -> x축에 배치
  geom_bar(stat = "identity", width = 0.7, fill = "black") + # 막대그래프 그리기(stat="identity"는 값 그대로 쓰는 것)
  geom_text(aes(label = format(발생건수, big.mark = ",")), # 숫자에 쉼표 붙이기
            hjust = 0.7, size = 3, color="red") + 
  ggtitle("죄종별 서울 전체 발생건수") +
  labs(x = "죄종") +
  coord_flip() + # 그래프를 가로로 눕히기
  expand_limits(x = 6.5) + # 라벨이 잘리지 않게 오른쪽 여백 확보
  theme(plot.title = element_text(color = "black", size = 14, face = "bold"))


# ===================================
# 4. 경찰서별 총 발생건수 (상위 10개)
# ===================================
# == 경찰서별로 묶어서 합계 계산 == 
서별_발생 <- aggregate(df_발생[, "건수"], by = list(경찰서 = df_발생$구분), FUN = sum)
# 두 번째 열 이름을 '발생건수'로 바꾸기
names(서별_발생)[2] <- "발생건수"
서별_발생 <- 서별_발생[order(-서별_발생$발생건수), ]
서별_발생
# 정렬된 데이터에서 상위 10개만 가져오기
서별_top10 <- 서별_발생[1:10, ]

# == 그래프 그리기(위 그래프와 설명 동일!!) == 
ggplot(서별_top10, aes(x = reorder(경찰서, 발생건수), y = 발생건수)) +
  geom_bar(stat = "identity", width = 0.7, fill = "black") +
  geom_text(aes(label = format(발생건수, big.mark = ",")),
            hjust = 1.1, size = 3, color="white") + 
  ggtitle("경찰서별 총 발생건수 (상위 10)") +
  labs(x = "경찰서") +
  coord_flip() +
  theme(plot.title = element_text(color = "black", size = 14, face = "bold"))


# ==============
# 5. 검거율 계산
# ==============
# == 경찰서&죄종 두 개 기준으로 동시에 묶어서 합계 계산 == 
발생_집계 <- aggregate(df_발생[, "건수"], by = list(경찰서 = df_발생$구분, 죄종 = df_발생$죄종), FUN = sum)
names(발생_집계)[3] <- "발생"
검거_집계 <- aggregate(df_검거[, "건수"], by = list(경찰서 = df_검거$구분, 죄종 = df_검거$죄종), FUN = sum)
names(검거_집계)[3] <- "검거"

# == 발생 데이터 + 검거 데이터를 경찰서&죄종 기준으로 합치기 == 
df_합계 <- merge(발생_집계, 검거_집계, by = c("경찰서", "죄종"))
# 검거율 = 검거 ÷ 발생 × 100 (round(..., 1)은 소수점 1자리까지)
df_합계$검거율 <- round(df_합계$검거 / df_합계$발생 * 100, 1)
# 발생건수가 0인 경우 검거율을 빈칸 처리(0으로 나누면 오류 발생)
df_합계$검거율[df_합계$발생 == 0] <- NA
head(df_합계)


# ============================
# 6. 죄종별 평균 검거율 그래프
# ============================
# == 죄종별로 묶어서 검거율 평균 계산 == (na.rm = TRUE는 빈칸(NA) 무시하고 평균 내라는 뜻)
죄종_검거율 <- aggregate(df_합계[, "검거율"], by = list(죄종 = df_합계$죄종), FUN = function(x) round(mean(x, na.rm = TRUE), 1))
names(죄종_검거율)[2] <- "평균검거율"
죄종_검거율 <- 죄종_검거율[order(-죄종_검거율$평균검거율), ]
죄종_검거율

# == 그래프 그리기 == 
ggplot(죄종_검거율, aes(x = reorder(죄종, 평균검거율), y = 평균검거율)) +
  geom_bar(stat = "identity", width = 0.7, fill = "black") +
  geom_text(aes(label = paste0(as.character(평균검거율), "%")), hjust = 1.1, size = 3, color="white") +
  ggtitle("죄종별 평균 검거율 (%)") +
  labs(x = "죄종", y = "검거율 (%)") +
  coord_flip() +
  theme(plot.title = element_text(color = "black", size = 14, face = "bold"))


# =============================================
# 7. 경찰서별 발생 vs 검거 비교 (꺾은선 그래프)
# =============================================
# df_발생이 아닌 crime 전체에서 집계 -> 발생·검거 구분을 유지한 채로 경찰서별 합계 계산
서별_비교 <- aggregate(crime[, "건수"], by = list(경찰서 = crime$구분, 발생검거 = crime$발생검거), FUN = sum)
names(서별_비교)[3] <- "건수"
# 전체 발생건수 기준으로 경찰서 순서 정렬
경찰서_순서 <- 서별_발생$경찰서  # 이미 내림차순 정렬해둔 경찰서 순서 그대로 가져오기
# 경찰서를 factor(범주형)로 바꾸면서 순서 지정 -> 안 하면 그래프 x축이 알파벳 순으로 멋대로 정렬됨
서별_비교$경찰서 <- factor(서별_비교$경찰서, levels = rev(경찰서_순서)) # rev는 순서 뒤집기

# == 그래프 출력 == 
ggplot(서별_비교, aes(x = 경찰서, y = 건수,
                  colour = 발생검거, group = 발생검거)) + # colour = 발생/검거를 색깔로 구분, group = 발생끼리, 검거끼리 각각 선으로 이어줌
  geom_line() + # 선 긋기
  geom_point(size = 4, shape = 19, alpha = 0.5) + # 점 찍기(투명도 50%)
  ggtitle("경찰서별 발생·검거 건수 비교") +
  ylab("건수") +
  theme(plot.title = element_text(color = "black", size = 14, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1)) # x축 경찰서 이름을 45도로 기울이기(이름이 겹치지 않게)


# =========================
# 8. 범죄 유형 간 상관 분석
# =========================
# install.packages("reshape2")
library(reshape2)

# == 데이터 모양 변환 == 경찰서 ~ 죄종 : 경찰서는 행, 죄종은 열, value.var: 발생건수를 칸 안에 채움
발생_wide <- dcast(발생_집계, 경찰서 ~ 죄종, value.var = "발생")
# 경찰서 열을 행 이름으로 옮기고 열은 삭제(cor() 함수에 숫자만 넣어야 함)
rownames(발생_wide) <- 발생_wide$경찰서
발생_wide$경찰서 <- NULL

# == 상관계수 행렬 ==
# 죄종들 사이 상관계수 계산해서 행렬 만들기(complete.obs는 빈칸 있는 행 제외하고 계산)
cor_matrix <- cor(발생_wide, use = "complete.obs")
# 소수점 2자리로 반올림해서 콘솔에 출력(확인용)
round(cor_matrix, 2)

# == 상관계수 히트맵 ==
# install.packages("corrplot")  
library(corrplot)
# corrplot 한글 폰트 설정(이거 없으면 한글 깨짐)
par(family = "AppleGothic", mar = c(0, 2, 6, 5))
corrplot(cor_matrix,
         method = "color", # 히트맵 색깔 채우기
         type = "upper", # 위쪽 삼각형만(대칭이라 반만 보여줘도 됨)
         tl.col = "black", # 라벨 글자 삭제
         tl.cex = 0.6, # 라벨 글자 크기(1이 기본)
         tl.srt = 0, # 라벨을 가로로
         addCoef.col = "white", # 상관계수 숫자 색깔 설정
         number.cex = 0.8, # 숫자 크기
         tl.offset = 0.6,
         cl.offset = 0.2,
         mar = c(1, 2, 4, 5)) # 그래프 여백 설정(c(아래, 왼쪽, 위, 오른쪽) 순서)
# 제목 추가
mtext("범죄 유형 간 상관계수 행렬", side = 3, line = 2, 
      cex = 1.2, font = 2, family = "AppleGothic")


# ================================
# 9. 인구 수에 따른 범죄 발생 건수
# ================================
# == 인구 CSV 불러오기 == (skip=2는 위에 쓸모없는 행 2줄 건너뛰기, header=FALSE는 첫 행을 열 이름으로 안 쓰기)
인구_raw <- read.csv("등록인구_20260616161211.csv", 
                   fileEncoding = "UTF-8", skip = 2, header = FALSE)
# 2~26번째 행, 2번째·4번째 열만 가져오기(자치구 이름, 인구수만 필요)
인구_raw <- 인구_raw[2:26, c(2, 4)]
# 열 이름 설정 
colnames(인구_raw) <- c("자치구", "인구수")
# "556,696" 같이 쉼표 있는 숫자에서 쉼표 제거하고 숫자로 변환(as.numeric)
인구_raw$인구수 <- as.numeric(gsub(",", "", 인구_raw$인구수))

# == 경찰서 -> 자치구 매핑 == 
매핑 <- data.frame(
  경찰서 = c("종로","혜화","중부","남대문","용산",
          "성동","광진","동대문","중랑","성북","종암",
          "강북","도봉","노원","은평","서대문","서부",
          "마포","양천","강서","구로","금천",
          "영등포","동작","방배","관악",
          "서초","강남","수서","송파","강동"),
  자치구 = c("종로구","종로구","중구","중구","용산구",
          "성동구","광진구","동대문구","중랑구","성북구","성북구",
          "강북구","도봉구","노원구","은평구","서대문구","서대문구",
          "마포구","양천구","강서구","구로구","금천구",
          "영등포구","동작구","동작구","관악구",
          "서초구","강남구","강남구","송파구","강동구"),
  # 분할수 : 한 자치구에 경찰서 몇 개인지 (인구 나눌 때 씀)
  분할수 = c(2,2,2,2,1,
          1,1,1,1,2,2,
          1,1,1,1,2,2,
          1,1,1,1,1,
          1,2,2,1,
          1,2,2,1,1)
)

# == 매핑 테이블이랑 인구 데이터를 자치구 기준으로 합치기 == 
매핑2 <- merge(매핑, 인구_raw, by = "자치구")
# 한 구에 경찰서 2개면 인구÷2(예: 강남구 56만 → 강남서 28만, 수서서 28만)
매핑2$인구수 <- round(매핑2$인구수 / 매핑2$분할수)
# 경찰서, 인구수 두 열만 남기기
인구 <- 매핑2[, c("경찰서", "인구수")]

# == 산점도 ==
# 경찰서별 발생건수 + 인구수 합치기
서별_인구 <- merge(서별_발생, 인구, by = "경찰서")
# x축=인구수, y축=발생건수로 그래프 준비(변수 p에 저장)
p <- ggplot(서별_인구, aes(x = 인구수, y = 발생건수)) +
  geom_point(size = 3, color = "blue", alpha = 0.6) + # 산점도 점 찍기
  geom_smooth(method = "lm", se = TRUE, color = "red") + # 빨간 회귀선 긋기(lm: 직선, se=TRUE: 회색 신뢰구간도 같이)
  geom_text(aes(label = 경찰서), vjust = -0.8, size = 3, family = "AppleGothic") + # 각 점 옆에 경찰서 이름 붙이기
  ggtitle("관할 인구 수와 범죄 발생건수의 관계") +
  labs(x = "인구 수 (명)", y = "발생건수") +
  theme(plot.title = element_text(color = "black", size = 14, face = "bold"))
# 산점도 출력
print(p)

# == 인구 수와 발생건수 사이 상관계수 == (0.7 이상이면 강한 양의 상관)
cor(서별_인구$인구수, 서별_인구$발생건수)


# ==========================
# 10. 발생 건수 vs 검거 건수
# ==========================
# == 검거 데이터에서 경찰서별로 건수 합계 == 
서별_검거 <- aggregate(df_검거[, "건수"], by = list(경찰서 = df_검거$구분), FUN = sum)
names(서별_검거)[2] <- "검거건수"
# 발생건수 + 검거건수 합치기
df_비교 <- merge(서별_발생, 서별_검거, by = "경찰서")

# == 산점도 + 대각선(발생=검거 기준선) + 회귀선 == 
ggplot(df_비교, aes(x = 발생건수, y = 검거건수)) +
  # 발생=검거인 기준 대각선 점선으로 긋기(모든 점이 이 선 아래면 검거 < 발생 => 미검거 범죄 존재)
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") + # slope=1: 기울기 1(45도 대각선), intercept=0: y절편 0(원점 통과)
  geom_point(size = 3, color = "steelblue", alpha = 0.6) + # 점 찍기
  geom_smooth(method = "lm", se = TRUE, color = "red") + # 빨간 회귀선
  geom_text(aes(label = 경찰서), vjust = -0.8, size = 3) + # 점 옆에 경찰서 라벨 달기
  annotate("text", x = 3000, y = 3500,
           label = "발생건수 = 검거건수", color = "gray40",
           size = 3.0, angle = 0, family = "AppleGothic") +
  annotate("text", x = 4700, y = 3100,
           label = "회귀선 (실제 추세)", color = "red",
           size = 3.0, angle = 0, family = "AppleGothic") +
  ggtitle("경찰서별 발생건수 vs 검거건수") +
  labs(x = "발생건수", y = "검거건수") +
  theme(plot.title = element_text(color = "black", size = 14, face = "bold"))

# == 발생건수랑 검거건수 사이 상관계수 출력 == (1에 가까울수록 비례관계)
cor(df_비교$발생건수, df_비교$검거건수) 
