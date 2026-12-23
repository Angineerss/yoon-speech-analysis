## 텍스트 마이닝: 텍스트 비교 분석과 감정 분석 

## KoNLP를 처음 설치할 때만 아래 명령문을 실행합니다.
## KoNLP가 정상적으로 설치되어 있으면 패키지 불러오기부터 진행합니다.
# install.packages(c("multilinguer", "remotes"))
# multilinguer::install_jdk()
# JDK 설치 후에는 R/RStudio를 다시 시작한 다음 아래 코드를 실행합니다.
# install.packages(c("rJava", "stringr", "hash", "tau", "Sejong", "RSQLite"))
# remotes::install_github("haven-jeon/KoNLP", upgrade = "never",
#                         INSTALL_opts = "--no-multiarch")
# 참고: https://github.com/haven-jeon/KoNLP

## Scala 파일 관련 오류가 발생한 경우에만 다음을 확인합니다.
## 에러메세지가 나오면 에러 메세지에서 이야기한대로아래의 홈페이지에서
## https://repo1.maven.org/maven2/org/scala-lang/scala-library/2.11.8/scala-library-2.11.8.jar
## scala-library-2.11.8.jar 파일을 다운로드 받아서
## 수동으로 아래와 같은 (완전히 동일하지는 않음) 폴더에 복사하면 됩니다.
## C:/Users/XXX/AppData/Local/R/win-library/4.6/KoNLP/java


## 아래 분석용 패키지도 처음 한 번만 설치하면 됩니다.
# install.packages(c("dplyr", "tibble", "tidyr", "stringr", "tidytext",
#                    "ggplot2", "readr", "textclean"))
library(KoNLP)
library(dplyr)
library(tibble)
library(tidyr)
library(stringr)
library(tidytext)
library(ggplot2)
library(readr)
library(textclean)

## 형태소사전 설정
useNIADic()

## 작업 폴더를 자료 파일이 있는 폴더로 설정합니다.
# setwd("컴퓨터의 수업 자료 폴더")
## 필요한 파일: pres_yoon_address.txt, pres_lee_address.txt,
## speeches_presidents_2026.csv, knu_sentiment_lexicon.csv,
## news_comment_parasite.csv


# 윤석열 대통령 취임사 불러오기
raw_yoon <- readLines("pres_yoon_address.txt", encoding = "UTF-8")
yoon <- raw_yoon %>%
  as_tibble() %>%
  mutate(president = "yoon")

# 이재명 대통령 연설문 불러오기
raw_lee <- readLines("pres_lee_address.txt", encoding = "UTF-8")
lee <- raw_lee %>%
  as_tibble() %>%
  mutate(president = "lee")

# 데이터 합치기
bind_speeches <- bind_rows(lee, yoon) %>%
  select(president, value)

head(bind_speeches)
tail(bind_speeches)

# 데이터 전처리 및 토큰화

speeches <- bind_speeches %>%
  mutate(value = str_replace_all(value, "[^가-힣]", " "),
         value = str_squish(value))
speeches

# 명사 기준 토큰화  (KoNLP 패키지 설치 필수)
# 토큰화
speeches <- speeches %>%
  unnest_tokens(input = value,
                output = word,
                token = extractNoun)
View(speeches)

#  두 연설문의 단어 빈도 구하기
frequency <- speeches %>%
  count(president, word) %>% # 연설문 및 단어별 빈도
  filter(str_count(word) > 1) # 두 글자 이상 추출
head(frequency)

# 대통령별로 자주 사용된 단어 추출하기
top10 <- frequency %>%
  arrange(word) %>% # 빈도 동점이면 단어 순서로 결정
  group_by(president) %>% # president별로 분리
  slice_max(n, n = 10) %>% # 동점은 포함하므로 10개를 넘을 수 있음
  ungroup()
top10
print(top10, n=22)

## 빈도 동점 제외하고 추출 (with_ties = FALSE 옵션 사용)
top10 <- frequency %>%
  arrange(word) %>% # 빈도 동점이면 단어 순서로 결정
  group_by(president) %>% # president별로 분리
  slice_max(n, n = 10, with_ties = FALSE) %>% # 최대 10개 추출
  ungroup()
top10

## 막대그래프 만들기

# theme_set(theme_grey(base_family = "NanumGothic"))
# Mac에서 한글이 깨질 경우 사용 (NanumGothic체가 컴퓨터에 설치되었을 경우)

# facet_wrap() 사용: 변수의 항목별로 그래프 만들기
ggplot(top10, aes(x = reorder(word, n),
                  y = n,
                  fill = president)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ president) # 대통령 (president)별로 그래프 만들기

# 그래프의 y축 항목을 대통령별로 표시
#  y 축을 통일 : fixed (기본값)
# 범주별로 y축: free_y

ggplot(top10, aes(x = reorder(word, n),
                  y = n,
                  fill = president)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ president, # president별 그래프 생성
             scales = "free_y") # y축 통일하지 않음


# 특정 단어를 제거하면 어떨까?
top10 <- frequency %>%
  filter(word != "대한민국") %>%
  filter(word != "국민") %>%
  filter(word != "있습니") %>%
  group_by(president) %>%
  slice_max(n, n = 10, with_ties = FALSE) %>%
  ungroup()

# 그래프
ggplot(top10, aes(x = reorder(word, n),
                  y = n,
                  fill = president)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ president, # president별 그래프 생성
             scales = "free_y") # y축 통일하지 않음


# X축 정렬
ggplot(top10, aes(x = reorder_within(word, n, president),
                  y = n,
                  fill = president)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ president, scales = "free_y") +
  scale_x_reordered()+
  labs(x = NULL) # x축 삭제


## 오즈비 (odds ratio) 분석
## p가 단어의 비중이면 odds = p / (1 - p)입니다.
## 1을 더하는 것은 0 빈도 때문에 무한대가 생기는 것을 막기 위함.
## 데이터 구조 바꾸기 
## Long form에서 Wide form으로
df_long <- frequency %>%
  filter(word %in% c("국민", "세계", "우리")) # 공통으로 많이 사용한 단어
# 먼저 상위 10개로 제한하면, 실제 사용한 단어도 목록에서 빠져 0으로 처리될 수 있습니다.
df_long

df_wide <- df_long %>%
  pivot_wider(names_from = president,
              values_from = n,
              values_fill = list(n = 0)) # 오즈비 계산을 위해서는 관측되지 않은 자료를 0으로 변환 필요 

df_wide # 어떻게 평가?

frequency_wide <- frequency %>%
  pivot_wider(names_from = president,
              values_from = n,
              values_fill = list(n = 0)) 

## 단어의 비중을 나타낸 변수 추가

frequency_wide <- frequency_wide %>%
  mutate(ratio_lee = (lee + 1) / sum(lee + 1), # 평활화한 lee의 단어 비중
         ratio_yoon = (yoon + 1) / sum(yoon + 1), # 평활화한 yoon의 단어 비중
         odds_ratio = (ratio_lee / (1 - ratio_lee)) /
                      (ratio_yoon / (1 - ratio_yoon)))
# 기존의 ratio_lee / ratio_yoon은 '비중의 비율'입니다.
# 오즈비가 1보다 크면 이재명, 1보다 작으면 윤석열 대통령의 경우에 상대적으로 더 많이 사용한 단어입니다.
# 전처리 후 남은 두 글자 이상 명사를 기준으로 각 단어 빈도에 1을 더한 뒤 비중을 계산합니다.

frequency_wide %>%
  arrange(-odds_ratio)

frequency_wide %>%
  arrange(abs(log(odds_ratio)))

## 오즈비 기준으로 단어 추출
top10 <- bind_rows(
  frequency_wide %>%
    filter(odds_ratio > 1) %>%
    arrange(word) %>%
    slice_max(odds_ratio, n = 10, with_ties = FALSE),
  frequency_wide %>%
    filter(odds_ratio < 1) %>%
    arrange(word) %>%
    slice_min(odds_ratio, n = 10, with_ties = FALSE)
)
# 양쪽에서 각각 최대 10개를 선택합니다. 동점이면 단어 순서로 결정합니다.

# 이재명 연설문의 상대적 비중이 큰 단어
top10 %>%
  arrange(-odds_ratio)

# 윤석열 연설문의 상대적 비중이 큰 단어
top10 %>%
  arrange(odds_ratio)

## 막대그래프 만들기
# top10 추출
top10 <- top10 %>%
  mutate(president = ifelse(odds_ratio > 1, "lee", "yoon"),
         n = ifelse(odds_ratio > 1, lee, yoon))
top10

ggplot(top10, aes(x = reorder_within(word, n, president),
                  y = n,
                  fill = president)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ president, scales = "free") +
  scale_x_reordered() +
  labs(x = NULL) 

# 중요 단어가 사용된 문장 비교
# 원문 문장을 기준으로 토큰화
speeches_sentence <- bind_speeches %>%
  as_tibble() %>%
  unnest_tokens(input = value,
                output = sentence,
                token = "sentences",
                to_lower = FALSE, # 원문 대소문자를 유지
                collapse = "president") # 줄을 대통령별로 합친 뒤 문장으로 분리
# 서로 다른 연설문이 섞이지 않도록 president별로 묶습니다.
speeches_sentence
head(speeches_sentence)
tail(speeches_sentence)

# 주요 단어가 사용된 문장 추출하기 -str_detect()
speeches_sentence %>%
  filter(president == "yoon" & str_detect(sentence, "자유"))


# 주요 단어가 사용된 문장 추출하기 -str_detect()
speeches_sentence %>%
  filter(president == "lee" & str_detect(sentence, "대한민국"))

# 이재명, 윤석열 대통령에게 자유와 대한민국의 의미는?
speeches_sentence %>%
  filter(president == "lee" & str_detect(sentence, "자유"))

speeches_sentence %>%
  filter(president == "yoon" & str_detect(sentence, "대한민국"))

## 상대적 비중이 비슷한 단어: odds ratio가 1에 가까운 단어 추출
## abs(log(odds_ratio))는 오즈비 2와 0.5를 같은 거리로 취급합니다.
frequency_wide %>%
  arrange(abs(log(odds_ratio))) %>%
  head(10)

## 중요도가 비슷하면서 빈도가 높은 단어: 둘 모두 강조
frequency_wide %>%
  filter(lee >= 5 & yoon >= 5) %>%
  arrange(abs(log(odds_ratio))) %>%
  head(10)

# 로그 오즈비 구하기
frequency_wide <- frequency_wide %>%
  mutate(log_odds_ratio = log(odds_ratio))
frequency_wide

# lee에서 비중이 큰 단어
frequency_wide %>%
  arrange(-log_odds_ratio)

# yoon에서 비중이 큰 단어
frequency_wide %>%
  arrange(log_odds_ratio)

# 로그 오즈비 기준 top10
top10 <- frequency_wide %>%
  filter(log_odds_ratio != 0) %>% # 차이가 없는 단어는 어느 쪽에도 배정하지 않음
  arrange(word) %>%
  group_by(president = ifelse(log_odds_ratio > 0, "lee", "yoon")) %>%
  slice_max(abs(log_odds_ratio), n = 10, with_ties = FALSE) %>%
  ungroup()
top10

# 막대그래프
ggplot(top10, aes(x = reorder(word, log_odds_ratio),
                  y = log_odds_ratio,
                  fill = president)) +
  geom_col() +
  coord_flip() +
  labs(x = NULL) 


## TF_IDF 분석
# speeches_presidents_2026.csv (대통령별 연설문 비교 분석)
# 데이터 불러오기
# read_csv()는 CSV를 읽어 tibble로 반환합니다.
raw_speeches <- read_csv("speeches_presidents_2026.csv", show_col_types = FALSE)
raw_speeches

# 기본적인 전처리
speeches <- raw_speeches %>%
  mutate(value = str_replace_all(value, "[^가-힣]", " "),
         value = str_squish(value))
# 토큰화
speeches <- speeches %>%
  unnest_tokens(input = value,
                output = word,
                token = extractNoun)
# 단어 빈도 구하기
frequency_tfidf <- speeches %>%
  count(president, word) %>%
  filter(str_count(word) > 1)
frequency_tfidf

frequency_tfidf <- frequency_tfidf %>%
  bind_tf_idf(term = word, # 단어
              document = president, # 텍스트 구분 기준
              n = n) %>% # 단어 빈도
  arrange(-tf_idf)
frequency_tfidf

# TF-IDF 기준으로 각 대통령이 강조한 단어 파악하기

## 이재명
frequency_tfidf %>% filter(president == "이재명")

## 윤석열
frequency_tfidf %>% filter(president == "윤석열")

## 문재인
frequency_tfidf %>% filter(president == "문재인")

## 박근혜
frequency_tfidf %>% filter(president == "박근혜")

## 이명박
frequency_tfidf %>% filter(president == "이명박")

## 노무현
frequency_tfidf %>% filter(president == "노무현")

## 그래프 만들기
# 주요 단어 추출
top10 <- frequency_tfidf %>%
  group_by(president) %>%
  slice_max(tf_idf, n = 10, with_ties = FALSE) %>%
  ungroup()
# 그래프 순서 정하기
top10$president <- factor(top10$president,
                          levels = c("이재명", "윤석열", "문재인", 
                                     "박근혜", "이명박", "노무현"))
# 막대 그래프 만들기
ggplot(top10, aes(x = reorder_within(word, tf_idf, president),
                  y = tf_idf,
                  fill = president)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  facet_wrap(~ president, scales = "free", ncol = 2) +
  scale_x_reordered() +
  labs(x = NULL) 


## 감정사전 불러오기
dic <- read_csv("knu_sentiment_lexicon.csv", show_col_types = FALSE) %>%
  select(word, polarity) %>%
  filter(!is.na(word), word != "") %>%
  distinct(word, polarity) # 동일한 단어-점수의 중복 제거

# 긍정 단어
dic %>%
  filter(polarity == 2) %>%
  arrange(word)


# 부정 단어
dic %>%
  filter(polarity == -2) %>%
  arrange(word)

# 이모티콘
dic %>%
  filter(!str_detect(word, "[가-힣]")) %>%
  arrange(word)


# 문장의 감정점수 계산하기
df <- tibble(sentence = c("디자인 예쁘고 마감도 좋아서 만족스럽다.",
                          "디자인은 괜찮다. 그런데 마감이 나쁘고 가격도 비싸다."))
df

# words 토큰화는 어절의 활용형을 그대로 사용하므로 사전과 정확히 일치해야 합니다.
# 이모티콘·여러 단어로 된 표현·부정문·풍자를 모두 처리하는 방식은 아닙니다.
df <- df %>%
  unnest_tokens(input = sentence,
                output = word,
                token = "words",
                drop = FALSE) # 원문을 제거하지 않음
df

# 단어에 감정점수 부여 
df <- df %>%
  left_join(dic, by = "word") %>%
  mutate(matched = !is.na(polarity), # 사전에서 찾은 단어인지 별도로 기록
         polarity = coalesce(polarity, 0)) # 사전 미등록 단어는 합산할 때 0으로 처리
df

# 문장 별로 감정 점수 합산
score_df <- df %>%
  group_by(sentence) %>%
  summarise(score = sum(polarity))
score_df

# 기생충 댓글 분석
# 데이터 불러오기
raw_news_comment <- read_csv("news_comment_parasite.csv", show_col_types = FALSE)
# 기본적인 전처리
news_comment <- raw_news_comment %>%
  mutate(id = row_number()) %>% # 같은 내용의 댓글도 서로 다른 관측치로 구분
  mutate(reply = str_squish(replace_html(reply))) %>%
  filter(reply != "") # 결측·빈 댓글은 분석에서 제외
# replace_html(): HTML 태그·특수 문자를 정리한 뒤 연속 공백 제거
# HTML 정리만으로 문장부호형 이모티콘이 words 토큰으로 보존되지는 않습니다.
# 데이터 구조 확인
View(news_comment)

# 토큰화
word_comment <- news_comment %>%
  unnest_tokens(input = reply,
                output = word,
                token = "words",
                drop = FALSE)
word_comment %>%
  select(word, reply)

# 감정 점수 부여 (dic, 감정사전 활용)
word_comment <- word_comment %>%
  left_join(dic, by = "word") %>%
  mutate(matched = !is.na(polarity), # 사전에서 찾은 단어인지 별도로 기록
         polarity = coalesce(polarity, 0)) # 사전 미등록 단어는 합산할 때 0으로 처리

## Check
word_comment %>%
  select(word, polarity)

# 자주 사용된 감정 단어 살펴보기
# 감정 분류: +1/+2는 긍정, -1/-2는 부정, 0은 아래 기준에서 neu로 표시
# 강한 감정(±2)만 보고 싶다면 별도로 filter(abs(polarity) == 2)를 사용합니다.
word_comment <- word_comment %>%
  mutate(sentiment = ifelse(polarity > 0, "pos",
                            ifelse(polarity < 0, "neg", "neu")))
word_comment %>%
  count(sentiment)

# 시각화
# top10감정 분류
top10_sentiment <- word_comment %>%
  filter(sentiment != "neu") %>%
  count(sentiment, word) %>%
  arrange(word) %>%
  group_by(sentiment) %>%
  slice_max(n, n = 10, with_ties = FALSE) %>%
  ungroup()
top10_sentiment
print(top10_sentiment, n=22)


# 막대 그래프 만들기
ggplot(top10_sentiment, aes(x = reorder_within(word, n, sentiment),
                            y = n,
                            fill = sentiment)) +
  geom_col() +
  coord_flip() +
  geom_text(aes(label = n), hjust = -0.3) +
  facet_wrap(~ sentiment, scales = "free") +
  scale_x_reordered() +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + # 막대-그래프 간격 넓히기
  labs(x = NULL)

# 댓글별 감정 점수
score_comment <- word_comment %>%
  group_by(id, reply) %>%
  summarise(score = sum(polarity), matched_n = sum(matched), .groups = "drop") %>%
  right_join(news_comment %>% select(id, reply), by = c("id", "reply")) %>%
  mutate(score = coalesce(score, 0), matched_n = coalesce(matched_n, 0L))

score_comment %>%
  select(score, reply)

# 긍정 댓글
score_comment %>%
  select(score, reply) %>%
  arrange(-score)

# 부정 댓글
score_comment %>%
  select(score, reply) %>%
  arrange(score)

# 감정 분류하고 막대 그래프 만들기
# 감정 분류하기
# neu는 점수가 0인 범주입니다. 실제 중립, 긍정·부정의 상쇄, 사전 미등록을 포함합니다.
score_comment <- score_comment %>%
  mutate(sentiment = ifelse(score >= 1, "pos",
                            ifelse(score <= -1, "neg", "neu")))

# 감정 빈도와 비율 구하기
frequency_score <- score_comment %>%
  count(sentiment) %>%
  complete(sentiment = c("pos", "neu", "neg"), fill = list(n = 0L)) %>%
  mutate(ratio = n / sum(n) * 100)
frequency_score

# 막대 그래프 만들기
ggplot(frequency_score, aes(x = sentiment, y = n, fill = sentiment)) +
  geom_col() +
  geom_text(aes(label = n), vjust = -0.3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  scale_x_discrete(limits = c("pos", "neu", "neg")) # x축의 순서 정하기


# 감정 범주별 단어 빈도 구하기
# 토큰화하고 두 글자 이상 단어만 남기기
comment <- score_comment %>%
  unnest_tokens(input = reply, # 단어 기준 토큰화
                output = word,
                token = "words",
                drop = FALSE) %>%
  filter(str_detect(word, "[가-힣]") & # 한글 추출
           str_count(word) >= 2) # 두 글자 이상 추출

# 감정 및 단어별 빈도 구하기
frequency_word <- comment %>%
  filter(str_count(word) >= 2) %>%
  count(sentiment, word, sort = TRUE)
frequency_word

# 긍정 댓글 고빈도 단어
frequency_word %>%
  filter(sentiment == "pos")

# 부정 댓글 고빈도 단어
frequency_word %>%
  filter(sentiment == "neg")

# 상대적으로 자주 사용된 단어 비교하기
# 로그 오즈비 이용

# wide form으로 변환
comment_wide <- frequency_word %>%
  filter(sentiment != "neu") %>% # 중립 제외
  pivot_wider(names_from = sentiment,
              values_from = n,
              values_fill = list(n = 0))
comment_wide

# 로그 오즈비 구하기
comment_wide <- comment_wide %>%
  mutate(ratio_pos = (pos + 1) / sum(pos + 1),
         ratio_neg = (neg + 1) / sum(neg + 1),
         log_odds_ratio = qlogis(ratio_pos) - qlogis(ratio_neg))
# qlogis(p) = log(p / (1 - p))이며, 두 로그 오즈의 차이가 로그 오즈비입니다.
comment_wide

# top10선택
top10 <- comment_wide %>%
  filter(log_odds_ratio != 0) %>%
  arrange(word) %>%
  group_by(sentiment = ifelse(log_odds_ratio > 0, "pos", "neg")) %>%
  slice_max(abs(log_odds_ratio), n = 10, with_ties = FALSE) %>%
  ungroup()
top10

# 막대 그래프 만들기
ggplot(top10, aes(x = reorder(word, log_odds_ratio),
                  y = log_odds_ratio,
                  fill = sentiment)) +
  geom_col() +
  coord_flip() +
  labs(x = NULL)

# 감정 사전 수정하기

# "소름"이 사용된 댓글
score_comment %>%
  filter(str_detect(reply, "소름")) %>%
  select(reply)


# "미친"이 사용된 댓글
score_comment %>%
  filter(str_detect(reply, "미친")) %>%
  select(reply)

## 단어 사전 수정
dic %>% filter(word %in% c("소름", "소름이", "미친"))

## 단어 사전 수정 (이 댓글 자료에서 세 표현을 긍정 의미로 재분류하는 실습)
## 원문을 확인한 뒤 이 자료에 한정해 적용합니다.
## 같은 표현이 다른 문맥에서도 항상 긍정적이라는 의미는 아닙니다.
new_dic <- dic %>%
  mutate(polarity = ifelse(word %in% c("소름", "소름이", "미친"), 2, polarity))
new_dic %>% filter(word %in% c("소름", "소름이", "미친"))

# 수정한 사전으로 감정 점수 부여
new_word_comment <- word_comment %>%
  select(-polarity, -sentiment, -matched) %>% # 이전 점수·분류를 제거
  left_join(new_dic, by = "word") %>%
  mutate(matched = !is.na(polarity),
         polarity = coalesce(polarity, 0),
         sentiment = ifelse(polarity > 0, "pos",
                            ifelse(polarity < 0, "neg", "neu")))

# 댓글별 감정 점수 구하기
new_score_comment <- new_word_comment %>%
  group_by(id, reply) %>%
  summarise(score = sum(polarity), matched_n = sum(matched), .groups = "drop") %>%
  right_join(news_comment %>% select(id, reply), by = c("id", "reply")) %>%
  mutate(score = coalesce(score, 0), matched_n = coalesce(matched_n, 0L))
new_score_comment %>%
  select(score, reply) %>%
  arrange(-score)

# 감정 분류하기
# 1점 기준으로 긍정 중립 부정 분류
new_score_comment <- new_score_comment %>%
  mutate(sentiment = ifelse(score >= 1, "pos",
                            ifelse(score <= -1, "neg", "neu")))

# 수정한 감정 사전 활용
new_score_comment %>%
  count(sentiment) %>%
  mutate(ratio = n/sum(n)*100)

# 분석 결과 비교
target_pattern <- "소름|소름이|미친"

# 원본 감정 사전 활용
score_comment %>%
  filter(str_detect(reply, target_pattern)) %>%
  count(sentiment)

# 수정한 감정 사전 활용
new_score_comment %>%
  filter(str_detect(reply, target_pattern)) %>%
  count(sentiment)

# 감정 범주별 주요 단어 살펴보기

# 토큰화 및 전처리
new_comment <- new_score_comment %>%
  unnest_tokens(input = reply,
                output = word,
                token = "words",
                drop = FALSE) %>%
  filter(str_detect(word, "[가-힣]") &
           str_count(word) >= 2)
# 감정 및 단어별 빈도 구하기
new_frequency_word <- new_comment %>%
  count(sentiment, word, sort = TRUE)


# Wide form으로 변환
new_comment_wide <- new_frequency_word %>%
  filter(sentiment != "neu") %>%
  pivot_wider(names_from = sentiment,
              values_from = n,
              values_fill = list(n = 0))
# 로그 오즈비 구하기
new_comment_wide <- new_comment_wide %>%
  mutate(ratio_pos = (pos + 1) / sum(pos + 1),
         ratio_neg = (neg + 1) / sum(neg + 1),
         log_odds_ratio = qlogis(ratio_pos) - qlogis(ratio_neg))


new_top10 <- new_comment_wide %>%
  filter(log_odds_ratio != 0) %>%
  arrange(word) %>%
  group_by(sentiment = ifelse(log_odds_ratio > 0, "pos", "neg")) %>%
  slice_max(abs(log_odds_ratio), n = 10, with_ties = FALSE) %>%
  ungroup()
ggplot(new_top10, aes(x = reorder(word, log_odds_ratio),
                      y = log_odds_ratio,
                      fill = sentiment)) +
  geom_col() +
  coord_flip() +
  labs(x = NULL)

# 주요 단어 댓글 살펴보기
# 긍정 댓글 원문
# 축하
new_score_comment %>%
  filter(sentiment == "pos" & str_detect(reply, "축하")) %>%
  select(reply)
# 소름
new_score_comment %>%
  filter(sentiment == "pos" & str_detect(reply, "소름")) %>%
  select(reply)

# 부정댓글 원문
# 좌빨
new_score_comment %>%
  filter(sentiment == "neg" & str_detect(reply, "좌빨")) %>%
  select(reply)

# 못한
new_score_comment %>%
  filter(sentiment == "neg" & str_detect(reply, "못한")) %>%
  select(reply)


