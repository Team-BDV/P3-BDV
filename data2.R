# Data 2 | reusable Shiny module. No model fitting or raw data reads here.
# source("data2.R"); d2 <- data2Load("data2_cache.rds")
# UI: tabPanel("Data 2", data2UI("data2")); server: data2Server("data2", d2)
library(shiny)
library(plotly)
library(dplyr)
library(tidyr)

# Standard Plotly colors distinguish data series without a custom UI theme.
D2_GREEN <- "#2ca02c"; D2_ORANGE <- "#ff7f0e"; D2_BLUE <- "#1f77b4"
D2_AGE <- c("65–69","70–74","75–79","80+")
data2Load <- function(path="data2_cache.rds") {
  if (!file.exists(path)) return(NULL)
  x <- readRDS(path)
  if (!identical(x$version,1L)) stop("Data 2 cache version mismatch. Run prepare_data2.R again.")
  x
}
d2_panel <- function(title,...,note=NULL) tags$section(class="d2-panel",h4(title),...,if(!is.null(note)) p(class="help-block",note))
d2_details <- function(title,...) tags$details(class="d2-details",tags$summary(title),div(class="d2-detail-body",...))
d2_why <- function(q,why) tagList(h3(q),p(why))
d2_plot <- function(id,height="350px") plotlyOutput(id,height=height)
d2_table <- function(id) div(class="table-responsive",tableOutput(id))
# Use Shiny's Bootstrap grid so the parent app controls the theme.
d2_row <- function(...) {
  items <- list(...)
  fluidRow(lapply(items,function(item) column(12 / length(items),item)))
}

data2UI <- function(id) {
  ns <- NS(id)
  div(class="d2-root",
    tags$style(HTML("
      .d2-root {max-width:1080px;margin:24px auto 56px;line-height:1.65;}
      .d2-root h2 {font-size:28px;margin-bottom:8px;}
      .d2-root h3 {font-size:22px;margin:30px 0 10px;}
      .d2-root h4 {font-size:18px;margin:0 0 16px;}
      .d2-root .d2-subtitle {color:#666;margin-bottom:24px;}
      .d2-root .nav-tabs {margin:24px 0 28px;}
      .d2-root .nav-tabs>li>a {padding:12px 16px;}
      .d2-root .d2-panel {padding:24px 0;border-bottom:1px solid #e7e7e7;}
      .d2-root .d2-panel:last-child {border-bottom:0;}
      .d2-root .help-block {font-size:13px;line-height:1.65;margin-top:12px;color:#666;}
      .d2-root .d2-details {margin:16px 0;border:1px solid #e5e5e5;border-radius:6px;}
      .d2-root .d2-details>summary {cursor:pointer;padding:12px 16px;font-weight:500;}
      .d2-root .d2-detail-body {padding:0 18px 16px;}
      .d2-root .d2-controls {margin:16px 0 0;}
      .d2-root .d2-controls .form-group {margin-bottom:8px;}
      .d2-root .table {margin:12px 0;font-size:14px;}
      .d2-root li {margin-bottom:6px;}
      @media(max-width:767px) {
        .d2-root {margin-top:16px;}
        .d2-root h2 {font-size:24px;}
        .d2-root .nav-tabs>li>a {padding:10px 8px;font-size:13px;}
      }
    ")),
    h2("수분 섭취량이 적은 노인은 누구인가?"),
    p(class="d2-subtitle","국민건강영양조사 2022–2024 · 65세 이상 | 총수분 AI 미달 집단의 인구학적·식이 특성 탐색"),
    uiOutput(ns("status")),
    conditionalPanel("input.section === 'pca' || input.section === 'models'",ns=ns,
      div(class="d2-controls",selectInput(ns("analysis_year"),"PCA·회귀 분석 연도",choices=2022:2024,selected=2024)),
      p(class="help-block","기본 분석은 2024년입니다. 연도를 바꾸면 PCA와 회귀 결과에 함께 적용됩니다.")),
    tabsetPanel(id=ns("section"),type="tabs",
      tabPanel("1. 데이터·EDA",value="eda",
        d2_why("총수분 AI 미달은 어느 집단에서 흔한가?","물·총수분 분포로 섭취 수준을 확인하고, 성별·연령대별 미달 비율로 저섭취 집단의 특성을 살펴봅니다."),
        d2_panel("분석 데이터와 수분 섭취량 정의",
          p("65세 이상 개인의 24시간 회상법(24RC) 기록을 개인 × 식품 행렬로 변환하고, 연도별로 고차원 분석을 반복합니다."),
          p(strong("연구 질문: "),"65세 이상 노인 중 총수분 충분섭취량(AI) 기준에 미달하는 집단은 누구이며, 이들의 식이 특성은 어떠한가?"),
          p(strong("저섭취 집단(lower intaker): "),"하루 총수분이 남성 2,100 mL / 여성 1,800 mL 미만인 사람으로 정의합니다. 기준 이상인 사람을 비교 집단으로 둡니다."),
          p(strong("총수분(mL) = 물(컵 × 200) + 식품 수분. "),"EDA와 PCA 집단 비교에 같은 정의를 적용합니다. 물을 적게 마시는 것만으로 총수분 AI 미달로 분류하지 않습니다."),
          p(class="help-block","보조 질문: 식이 정보는 물 섭취량(컵)을 얼마나 설명하는가? 회귀 분석은 연속형 물 섭취량을 대상으로 하며 AI 미달 집단을 예측하는 분류모델이 아닙니다."),
          textOutput(ns("sample_note")),
          d2_details("데이터 정제와 연도별 표본·변수 수",
            tags$ol(tags$li("65세 이상 중 물 섭취량과 24RC 응답이 있는 개인을 선정합니다."),
              tags$li("음식코드는 뒤 4자리로 통합하고, 2명 이상 섭취한 재료·음식을 남깁니다."),
              tags$li("개인 × 재료·음식 행렬에 log1p(g)를 적용합니다. 미섭취는 0, 분산이 0인 변수는 제외합니다.")),
            d2_table(ns("dim_table")),
            p(class="help-block","p는 재료(f_)와 음식(d_) 변수 수입니다. 식품군(g_)은 별도 보조 분석에 사용합니다."),
            p(class="help-block","기준 출처: 보건복지부·한국영양학회, 2020 한국인 영양소 섭취기준, 수분의 성별·연령별 총수분 충분섭취량. 65–74세와 75세 이상 모두 남성 2,100 / 여성 1,800 mL/일입니다. ",
              tags$a("2020 KDRIs 공개자료",href="https://kns.or.kr/FileRoom/FileRoom_view.asp?BoardID=Kdr&idx=108",target="_blank",rel="noopener noreferrer")," · ",
              tags$a("성별·연령별 수분 기준표 확인",href="https://uemc.ac.kr/cancer/info/info_pg03_01.jsp?board_code=BOARD_1&board_sequence=19095&dept=&find=&search=&str_page=1",target="_blank",rel="noopener noreferrer")),
            p(class="help-block","물(N_WAT_C)은 보리차·결명자차·옥수수차 등을 포함합니다. 중복 가능 차류와 물 기록은 식품 수분·모델 입력에서 보수적으로 제외했으며, 조리수는 포함되지 않습니다. 모델은 식품 자체의 수분과 기계적으로 겹치는 관계를 줄이기 위해 총수분 대신 물을 사용합니다.")),
          note="AI 미달은 하루 관측 섭취량의 기준 비교이며, 실제 수분 부족이나 탈수를 진단하지 않습니다."),
        selectInput(ns("period"),"EDA 기간",choices=c("2022–2024 통합"="All","2022","2023","2024"),selected="All"),
        d2_panel("1. 하루 물 섭취량 분포",d2_plot(ns("water_hist")),
          textOutput(ns("water_note")),note="1컵 = 200 mL. 5컵·10컵 등 어림 응답에 몰릴 수 있는 자기보고 자료입니다."),
        d2_panel("2. 성별 총수분 섭취량 분포",d2_plot(ns("total_hist"),"390px"),
          note="성별로 AI 기준이 달라 분리했습니다. 막대는 성별 내 표본 비율(비가중), 점선은 AI 기준입니다. 두 패널의 축 범위는 같으며, 5명 미만 구간은 표시하지 않습니다."),
        d2_panel("3. 성별·연령대별 AI 미달 비율",
          radioButtons(ns("age_band"),"연령대 비교",choices=c("전기·후기 노인 (65–74 / 75+)"="age2","세부 연령대 (5세 단위)"="age5"),selected="age2",inline=TRUE),
          textOutput(ns("age_view_note")),d2_plot(ns("low_age")),
          d2_table(ns("age_table")),
          note="그래프와 표에 같은 기간·연령 구간을 적용합니다. AI 미달 비율과 평균 총수분은 영양조사 가중치를 적용한 기술통계입니다. 5세 단위로 전환하면 80세 이상까지의 변화를 확인할 수 있습니다.")),
      tabPanel("2. PCA",value="pca",
        d2_why("AI 미달 집단의 식이패턴은 어떻게 다른가?","수천 개 식품 변수를 PCA로 요약하고, loading으로 축의 의미를 확인한 뒤 AI 미달·이상 집단의 평균 score를 비교합니다."),
        d2_panel("1. Scree plot: 주성분별 설명률",d2_plot(ns("scree"),"320px"),textOutput(ns("scree_note")),
          note="설명률은 표준화된 전체 식품 변수의 분산 기준입니다. 물 섭취량의 예측 정확도를 뜻하지 않습니다."),
        d2_panel("2. PC별 주요 식품 loading",
          radioButtons(ns("pc"),"주성분",choices=paste0("PC",1:3),selected="PC1",inline=TRUE),
          d2_plot(ns("loading"),"430px"),
          note="절댓값이 큰 10개 식품입니다. 부호는 PC 내 방향이며 물 섭취와의 관련 방향이 아닙니다. PC 부호와 구성은 연도마다 달라질 수 있습니다. 전체 식품명·코드는 마우스를 올려 확인합니다."),
        d2_details("보조 해석 · 식품군 PCA loading heatmap",d2_plot(ns("group_heat"),"560px"),
          p(class="help-block","재료·음식을 식품군 수준으로 단순화한 별도의 PCA입니다. 위 고차원 PCA의 PC1–PC3와 같은 축이 아닙니다.")),
        d2_panel("3. AI 미달·이상 집단의 식이패턴 비교",
          p("저섭취 집단이 어떤 식품 구성의 축에서 다른 위치에 있는지 확인합니다. 위에서 선택한 PC의 loading과 함께 읽어 주세요."),
          d2_plot(ns("pc_groups"),"360px"),textOutput(ns("pc_group_note")),
          note="각 PC score를 해당 연도 전체 표본의 표준편차로 나눈 뒤 집단별 비가중 평균을 비교합니다. 0은 전체 표본 평균입니다. 성별·나이 보정이나 유의성 검정을 하지 않았으며, 연도별 PC는 구성·부호가 달라 직접 비교할 수 없습니다."),
        p(class="help-block","총수분에는 식품 수분도 포함되므로 식이 특성과 집단 구분은 일부 정보를 공유합니다. 평균 score 차이는 집단의 기술적 특성이며, 물 섭취 행동의 원인이나 집단을 정확히 구별하는 능력을 입증하지 않습니다."),
        d2_details("보조 탐색 · PC score와 물 섭취량",
          d2_plot(ns("score"),"420px"),
          p(class="help-block","원 크기는 셀 인원, 색은 평균 물 섭취량입니다. 개별 점 대신 5명 이상인 집계 셀을 표시합니다."),
          d2_table(ns("cor_table")),textOutput(ns("item_cor")),
          p(class="help-block","비영 식품 변수 수는 재료·음식을 함께 세므로 실제 반찬 가짓수와 같지 않습니다. 상관만으로 특정 식사 방식이나 인과관계를 단정하지 않습니다."))),
      tabPanel("3. 보조 회귀",value="models",
        d2_why("식이 정보만으로 물 섭취량을 설명하는 데 한계가 있는가?","저섭취 집단의 특성을 살펴본 뒤, 보조 분석으로 전체 노인의 물 섭취량(컵)과 식이 정보의 관련성을 탐색합니다. PCR·정규화 회귀의 CV 오차와 선택 식품을 비교합니다."),
        p(class="help-block","결과변수는 연속형 물 섭취량입니다. CV MSE는 AI 미달 집단의 분류 정확도가 아니며, 물 섭취량 예측 결과로 저섭취 집단의 특성을 대신 설명하지 않습니다."),
        d2_panel("1. PCR: PC 개수별 CV MSE",d2_plot(ns("pcr")),note="점선은 CV MSE가 가장 작은 PC 개수입니다. MSE가 작을수록 예측 오차가 작습니다."),
        d2_panel("2. 모델별 CV MSE 비교",d2_table(ns("cv_table")),textOutput(ns("cv_note")),
          note="Null은 평균 예측, Demographics는 성별·나이만 사용한 기준선입니다. 식이 모델은 성별·나이를 포함하지 않으므로 이 비교로 인구학 정보에 대한 식이 정보의 추가 기여를 판단할 수 없습니다. MSE 단위는 컵²이며, 같은 CV로 튜닝·비교한 탐색적 결과입니다."),
        d2_panel("3. 선택된 식품·음식",
          d2_details("선택 기준·비교 모델 변경 (기본: LASSO, 최소 CV 오차)",
            d2_row(selectInput(ns("model"),"모델",choices=c("LASSO","Elastic net")),
              radioButtons(ns("rule"),"λ 선택",choices=c("최소 CV 오차"="lambda.min","1-SE (보수적)"="lambda.1se"),inline=TRUE)),
            sliderInput(ns("food_n"),"표시할 최대 식품 수",min=5,max=30,value=20,step=5)),
          textOutput(ns("selection_note")),d2_plot(ns("food_coef"),"600px"),
          d2_details("선택 식품의 코드·계수 보기",d2_table(ns("food_table"))),
          note="성별·나이를 보정하지 않은 식이 모델입니다. 양수는 물 섭취와 양의 관련, 음수는 음의 관련이며, AI 미달 위험의 증가·감소를 뜻하지 않습니다. 단위는 log1p(섭취 g) 1단위당 컵입니다. 섭취자가 적거나 서로 상관된 식품의 선택은 불안정할 수 있습니다.")),
      tabPanel("4. 3개년 검증",value="validation",
        d2_why("보조 분석의 관련성은 다른 연도에도 반복되는가?","물 섭취량에 대한 모델 개선율 → 선택 식품 → 식품군의 일관성을 확인해, 한 해의 관계만으로 저섭취 집단의 식이 특성을 일반화하지 않도록 합니다. 연도별 독립 반복이며 다른 연도에 학습 모델을 적용하는 외부 검증은 아닙니다."),
        d2_panel("1. 연도별 모델 개선율",d2_plot(ns("stability_cv"),"380px"),
          note="평균 예측 대비 CV MSE 개선율입니다. 양수는 개선, 음수는 악화이며 모델의 우열이 해마다 반복되는지 살펴봅니다."),
        d2_panel("2. LASSO 선택 식품의 안정성",textOutput(ns("stability_note")),d2_table(ns("stable_table")),
          note="최소 CV 오차 기준으로 2개 연도 이상 선택된 식품입니다. 후보연도수는 해당 식품이 실제 분석 변수에 포함된 연도 수입니다."),
        d2_panel("3. 식품군별 물 섭취량과의 관련성",d2_plot(ns("group_fit"),"700px"),
          note="성별·나이와 모든 식품군을 함께 포함한 비가중 OLS 계수 및 탐색적 95% 신뢰구간입니다. 복합표본·다중비교 보정은 적용하지 않았습니다.")),
      tabPanel("5. 결론",value="conclusion",
        d2_why("저섭취 집단은 누구이며, 어디까지 설명할 수 있는가?","성별·연령대별 현황과 PCA 집단 비교로 중심 질문에 답하고, 물 섭취량에 대한 회귀 결과는 보조 근거로 정리합니다."),
        uiOutput(ns("conclusion")),
        d2_panel("제언",tags$ul(
          tags$li("AI 미달 비율이 높은 후기 노인(75세 이상), 특히 80세 이상에게 수분 섭취 현황 확인과 안내를 우선합니다."),
          tags$li("식사를 간단히 하는 노인에게도 실제 물 섭취 습관을 함께 확인합니다. 반찬 수를 늘리면 물 섭취가 늘어난다는 효과는 확인되지 않았습니다."),
          tags$li("물과 커피 등 음료의 섭취량을 각각 확인합니다. 음료도 수분에 기여하며, 이번 분석만으로 물과 음료의 대체 효과를 단정하지 않습니다."))),
        d2_details("분석의 한계와 해석 범위",tags$ul(
          tags$li("24RC 하루 기록과 자기보고 물은 장기적인 평소 섭취를 완전히 반영하지 않습니다."),
          tags$li("횡단면 자료이므로 인과관계를 판단할 수 없습니다. AI 미달은 실제 부족·탈수 유병률이 아닙니다."),
          tags$li("물과 겹칠 수 있는 차류를 제외하고 조리수도 포함하지 않아 총수분은 과소 추정될 수 있습니다."),
          tags$li("고차원 모델은 비가중 탐색 분석이며 CV 튜닝과 평가가 분리되지 않았습니다."),
          tags$li("희귀 식품, 재료·음식의 중복 표현, 복합표본 및 미측정 교란변수에 유의해야 합니다.")),
          p(class="help-block","자료: 국민건강영양조사 KNHANES 2022–2024, 65세 이상. 총수분 AI 기준: 2020 한국인 영양소 섭취기준. 상세 출처는 데이터·EDA의 정제 상세에 있습니다.")))
    )
  )
}

# Keep plot spacing and labels; use Plotly defaults for fonts and backgrounds.
d2_layout <- function(p,x="",y="",percent=FALSE,legend=TRUE,left=65,bottom=65) {
  p |> layout(showlegend=legend,dragmode=FALSE,
    margin=list(l=left,r=22,t=12,b=bottom),
    xaxis=list(title=x,automargin=TRUE,fixedrange=TRUE),
    yaxis=list(title=y,tickformat=if(percent) ".0%" else NULL,automargin=TRUE,fixedrange=TRUE),
    legend=list(orientation="h",x=0,y=-.22)) |>
    config(displayModeBar=FALSE,scrollZoom=FALSE,doubleClick=FALSE,responsive=TRUE)
}
d2_empty <- function(message) { plot_ly() |> layout(xaxis=list(visible=FALSE),yaxis=list(visible=FALSE),annotations=list(list(text=message,x=.5,y=.5,xref="paper",yref="paper",showarrow=FALSE))) |> config(displayModeBar=FALSE) }
d2_pct <- function(x) ifelse(is.finite(x),sprintf("%.1f%%",100*x),"—")
d2_num <- function(x,digits=0) ifelse(is.finite(x),formatC(x,format="f",digits=digits,big.mark=","),"—")
# Scores in the cache are divided by the full-year PC standard deviation.
# These are descriptive group means, not adjusted effects or classification scores.
d2_pc_group_text <- function(d,pc,year) {
  pair <- d[d$pc==pc,]
  low <- pair[pair$group=="AI 미달",]
  above <- pair[pair$group=="AI 이상",]
  if(nrow(low)!=1L || nrow(above)!=1L) return("해당 PC의 집단 비교 자료가 없습니다.")
  paste0(year,"년 ",pc,": AI 미달 ",d2_num(low$mean_score,2)," SD (n=",d2_num(low$n),
    "), AI 이상 ",d2_num(above$mean_score,2)," SD (n=",d2_num(above$n),
    "). 평균 차이(미달 − 이상)는 ",sprintf("%+.2f",low$mean_score-above$mean_score)," SD입니다.")
}

# Each reactive reads small aggregate tables. No SAS, PCA, glmnet or CV in server.
data2Server <- function(id,cache) {
  moduleServer(id,function(input,output,session) {
    available <- reactive({shiny::validate(shiny::need(!is.null(cache),"data2_cache.rds가 없습니다. prepare_data2.R을 먼저 실행하세요.")); cache})
    output$status <- renderUI({
      if(is.null(cache)) return(p(strong("분석 캐시가 없습니다. "),"README의 순서로 캐시를 생성한 뒤 앱을 다시 실행하세요."))
      if(!isTRUE(cache$water_reviewed) || !identical(cache$water_review$method,"exclude_water_like_records_v1")) return(p("수분 계산 기준을 적용하기 전의 캐시입니다. prepare_data2.R을 실행한 뒤 앱을 다시 시작하세요."))
      NULL
    })
    stats_all <- reactive(available()$eda$stats |> filter(period=="All"))
    old_rate <- reactive({d<-available()$eda$age5 |> filter(period=="All",age_band=="80+"); paste(paste(d$sex_lab,d2_pct(d$low_rate)),collapse=" / ")})
    ann <- function(yr) available()$annual[[as.character(yr)]]
    insights <- reactive({
      c <- available(); st <- stats_all(); cv <- c$cv_all |> filter(!model %in% c("Null","Demographics")); stab <- c$stability
      gf <- c$group_fit |> group_by(name) |> summarise(n_years=n_distinct(year),same=all(is.finite(estimate)) && n_distinct(sign(estimate))==1,sign=sign(first(estimate)),sig=sum(p_value<.05,na.rm=TRUE),.groups="drop") |> filter(n_years==length(c$years),same,sig>=2)
      pos <- paste(gf$name[gf$sign>0],collapse=", "); neg <- paste(gf$name[gf$sign<0],collapse=", ")
      list(a=paste0("3개년 표본의 AI 미달 가중 비율은 ",d2_pct(st$low_rate),"이며 80세 이상에서는 ",old_rate(),"입니다."),
           b=paste0("식이 변수 모델의 평균 기준선 대비 CV MSE 개선율은 연도·모델에 따라 ",d2_pct(min(cv$improve))," ~ ",d2_pct(max(cv$improve)),"입니다."),
           c=paste0("LASSO 선택 식품 ",nrow(stab),"개 중 ",sum(stab$n_years==1),"개는 한 해에만 선택됐습니다."),
           d=paste0("3개년 방향 일치 및 2개년 이상 명목 p<0.05인 식품군: 양(+) ",if(nzchar(pos)) pos else "없음"," / 음(−) ",if(nzchar(neg)) neg else "없음","."))
    })
    output$conclusion <- renderUI({
      c <- available(); i <- insights()
      years <- sort(c$years); latest <- as.character(max(years))
      age <- c$eda$age5 |> filter(period=="All")
      youngest <- age |> filter(age_band=="65–69") |> select(sex_lab,younger_mean=mean_total,younger_low=low_rate)
      oldest <- age |> filter(age_band=="80+") |> left_join(youngest,by="sex_lab")
      age_rates <- paste(vapply(c("남성","여성"),function(sex) {
        d <- age |> filter(as.character(sex_lab)==sex) |> arrange(match(as.character(age_band),D2_AGE))
        paste0(sex," ",paste(d2_pct(d$low_rate),collapse=" → "))
      },character(1)),collapse=" / ")
      age_gap <- paste(paste0(oldest$sex_lab," ",d2_num(oldest$younger_mean-oldest$mean_total)," mL"),collapse=" / ")
      demo <- c$annual[[latest]]$demo_coef
      pcr <- c$cv_all |> filter(model=="PCR") |> arrange(year)
      pcr_results <- paste(paste0(pcr$year,"년 ",sprintf("%+.1f%%",100*pcr$improve)),collapse=", ")
      demographic_wins <- c$cv_all |> filter(model!="Null") |> group_by(year) |>
        summarise(demo_mse=mse[model=="Demographics"],best_diet_mse=min(mse[model!="Demographics"]),.groups="drop") |>
        filter(demo_mse<best_diet_mse) |>
        pull(year)
      baseline_note <- if(length(demographic_wins))
        paste0(paste(demographic_wins,collapse="·"),"년에는 성별·나이만 사용한 기준선의 오차가 모든 식이 모델보다 작았습니다. 이는 식이 정보의 예측 이점이 제한적이라는 뜻이며, 요인의 인과적 영향력 순위는 아닙니다.") else
        "모델별 예측 오차 비교는 요인의 인과적 영향력 순위를 뜻하지 않습니다."
      conservative <- c$selection_all |> filter(rule=="lambda.1se")
      conservative_note <- if(nrow(conservative)>0 && all(conservative$n==0))
        "보수적인 1-SE 기준에서는 모든 연도의 LASSO·Elastic net이 식품을 하나도 선택하지 않았습니다." else
        "선택 식품 수는 규제 강도에 따라 달라지므로 최소 오차 기준과 1-SE 기준을 함께 확인해야 합니다."
      groups <- c$group_fit |> group_by(name) |>
        summarise(n_years=n_distinct(year),positive=all(is.finite(estimate) & estimate>0),
          sig_years=paste(year[is.finite(p_value) & p_value<.05],collapse="·"),sig=sum(p_value<.05,na.rm=TRUE),.groups="drop") |>
        filter(n_years==length(years),positive,sig>=2)
      positive_note <- if(nrow(groups)) paste0(
        paste(groups$name,collapse="·"),
        "는 섭취량이 많을수록 물 섭취량도 많은 방향의 관계가 3개년 모두 나타났습니다(성별·나이와 다른 식품군 보정). 명목 p<0.05인 연도는 ",
        paste(paste0(groups$name," ",groups$sig_years,"년"),collapse=", "),
        "입니다. 다중비교를 보정하지 않은 탐색적 결과입니다.") else
        "3개년 모두 양의 방향이고 2개년 이상 명목 p<0.05인 식품군은 없었습니다."
      stable <- c$stability |> filter(n_years>=2,same_sign)
      stable_note <- paste0("개별 식품에서는 ",paste(paste0(stable$name," (",stable$n_years,"개년, ",
        ifelse(stable$mean_coef>0,"+","−"),")"),collapse=", "),
        "가 반복 선택됐습니다. 식품군 회귀와 개별 식품 LASSO는 서로 다른 분석입니다.")
      beverage <- c$group_fit |> filter(name=="음료류") |> arrange(year)
      beverage_note <- if(nrow(beverage)==length(years) && all(beverage$estimate<0)) paste0(
        "음료류는 3개년 모두 음의 방향이지만, 명목 p<0.05인 연도는 ",
        if(any(beverage$p_value<.05)) paste0(paste(beverage$year[beverage$p_value<.05],collapse="·"),"년") else "없음",
        "입니다. 물과 음료의 대체 가능성을 탐색할 단서이며, 실제 대체 효과가 확인된 것은 아닙니다.") else
        "음료류의 관련 방향과 불확실성은 연도별 결과에서 함께 확인해야 합니다."
      pc2 <- c$annual[[latest]]$cor |> filter(pc=="PC2")
      diversity_note <- paste0(latest,"년 PC2와 비영 식품 변수 수의 상관은 r=",d2_num(pc2$items,2),
        "이지만, 이 변수 수와 물 섭취량의 직접 상관은 r=",d2_num(c$annual[[latest]]$item_water_cor,2),
        "으로 약합니다. 재료·음식 변수를 함께 센 값이므로 실제 반찬 가짓수나 '한식 식사'로 단정하지 않습니다.")
      group_note <- d2_pc_group_text(c$annual[[latest]]$pc_groups,"PC2",latest)
      tagList(
        d2_panel("1. 고령층일수록 AI 미달 비율이 높다",
          p("65세 이상 전체의 AI 미달 가중 비율은 ",strong(d2_pct(stats_all()$low_rate)),"입니다. 80세 이상은 ",old_rate(),"입니다."),
          p("80세 이상은 65–69세보다 하루 평균 총수분이 ",age_gap," 적습니다(성별 내 비교, 가중 평균)."),
          d2_details("세부 연령대·보정 결과",p("65–69 → 70–74 → 75–79 → 80+의 AI 미달 비율: ",age_rates),
            p(latest,"년 보정 LASSO의 나이 1세 증가당 관련성은 ",sprintf("%+.2f",demo["age"]),"컵/일, 여성은 남성 대비 ",sprintf("%+.2f",demo["sex"]),"컵/일입니다. 인과적 효과나 개인의 노화에 따른 변화를 뜻하지 않습니다."))),
        d2_panel("2. AI 미달 집단의 식이 특성은 PCA로 비교한다",
          p(group_note),
          p("PC2의 식품 구성은 해당 연도의 loading과 함께 해석합니다. 집단 평균 차이는 비가중·미보정 기술통계이며, 총수분과 식이 변수는 식품 수분 정보를 공유합니다. 저섭취의 원인이나 분류 성능으로 해석하지 않습니다."),
          d2_details("식품 변수 수와 물 섭취량의 관계",p(diversity_note))),
        d2_panel("3. 보조 분석: 식이 정보의 예측력과 반복성을 함께 본다",
          p("PCR의 평균 예측 대비 오차 개선율: ",pcr_results,". 연도별 결과가 일관되지 않습니다."),
          p("이 결과는 전체 노인의 물 섭취량(컵)에 관한 것이며, AI 미달 집단을 예측한 결과가 아닙니다."),
          p(i$c),d2_details("모델 비교 해석",p(baseline_note),p(conservative_note),
            p("식이 모델과 성별·나이 기준선은 별도 모델입니다. 성별·나이에 식이 정보를 추가했을 때의 이점은 이 비교로 검증하지 않았습니다.")),
          d2_details("연도별로 반복되는 식품·식품군의 관련성",p(positive_note),p(beverage_note),p(stable_note)))
      )
    })

    output$sample_note <- renderText(paste0("3개년 EDA 표본: ",d2_num(stats_all()$n),"명 · 연도별 고차원 분석 표본·변수 수는 정제 상세에서 확인할 수 있습니다."))
    output$water_note <- renderText({
      d <- available()$eda$stats |> filter(period==input$period)
      paste0("선택 기간의 하루 물 섭취량 중앙값은 ",d2_num(d$median_cup,1),"컵 (",d2_num(d$median_cup*200)," mL)입니다.")
    })
    output$cor_table <- renderTable({
      head(ann(input$analysis_year)$cor,3) |>
        transmute(주성분=pc,`물 섭취량과의 r`=round(water,3),`비영 식품 변수 수와의 r`=round(items,3))
    },striped=TRUE,spacing="s",digits=3)
    output$stability_note <- renderText({
      d <- available()$stability |> count(n_years,name="n") |> complete(n_years=1:3,fill=list(n=0))
      paste0("선택된 연도 수별 식품: ",paste(paste0(d$n_years,"개년 ",d$n,"개"),collapse=" / "),". 대부분의 식품이 한 해에만 선택되는지 확인합니다.")
    })
    output$dim_table <- renderTable({available()$dims |> transmute(연도=year,개인=n,재료=ingredients,음식=dishes,p=p,`p/n`=round(p/n,2),`0 비율`=d2_pct(sparsity),`p > n`=ifelse(p_gt_n,"Yes","No"))},striped=TRUE,spacing="xs")
    output$age_view_note <- renderText({
      req(input$period,input$age_band)
      period_label <- if(input$period=="All") "2022–2024 통합" else paste0(input$period,"년")
      groups <- if(input$age_band=="age5") D2_AGE else c("65–74","75+")
      paste0(period_label," · ",length(groups),"개 연령대: ",paste(groups,collapse=" / "))
    })
    period_data <- reactive({available()$eda[[input$age_band]] |> filter(period==input$period) |> mutate(age_band=factor(age_band,levels=if(input$age_band=="age5") D2_AGE else c("65–74","75+")))})
    output$water_hist <- renderPlotly({d<-available()$eda$water_hist |> filter(period==input$period);m<-available()$eda$stats |> filter(period==input$period) |> pull(median_cup);shiny::validate(shiny::need(nrow(d)>0,"표시할 자료 없음"));plot_ly(d,x=~bin,y=~n,type="bar",marker=list(color=D2_BLUE),hovertemplate="%{x} 컵<br>n=%{y}<extra></extra>") |> d2_layout("물 (컵/day)","표본 수",legend=FALSE) |> layout(shapes=list(list(type="line",x0=m,x1=m,y0=0,y1=1,yref="paper",line=list(color=D2_ORANGE,dash="dash"))))})
    output$total_hist <- renderPlotly({
      d <- available()$eda$total_hist |> filter(period==input$period)
      # Denominators include everyone in each sex, including suppressed bins.
      totals <- available()$eda$trend |>
        filter(input$period=="All" | as.character(year)==input$period) |>
        group_by(sex_lab) |> summarise(total_n=sum(n),.groups="drop")
      d <- d |> left_join(totals,by="sex_lab") |> mutate(proportion=n/total_n)
      shiny::validate(shiny::need(nrow(d)>0 && all(is.finite(d$proportion)),"표시할 자료 없음"))
      sexes <- c("남성","여성"); thresholds <- c(2100,1800)
      colors <- c(D2_BLUE,D2_GREEN)
      x_range <- c(0,max(d$bin+100,thresholds))
      y_range <- c(0,max(d$proportion)*1.15)
      panels <- lapply(seq_along(sexes),function(i) {
        q <- d |> filter(sex_lab==sexes[i])
        plot_ly(q) |> add_bars(x=~bin,y=~proportion,width=200,
          marker=list(color=colors[i]),name=sexes[i],
          text=~paste0(bin-100,"–",bin+100," mL 미만<br>",n,"명 / ",total_n,"명"),
          hovertemplate="%{text}<br>성별 내 비율: %{y:.1%}<extra></extra>") |>
          add_trace(x=rep(thresholds[i],2),y=y_range,type="scatter",mode="lines",inherit=FALSE,
            line=list(color=colors[i],dash="dash",width=2),hoverinfo="skip",showlegend=FALSE)
      })
      subplot(panels,nrows=1,shareY=TRUE,margin=.06) |>
        d2_layout("총수분 (mL/day)","성별 내 표본 비율",percent=TRUE,legend=FALSE,left=65,bottom=65) |>
        layout(xaxis=list(range=x_range),
          xaxis2=list(title="총수분 (mL/day)",range=x_range,automargin=TRUE,fixedrange=TRUE),
          yaxis=list(range=y_range,tickformat=".0%"),bargap=0,
          margin=list(t=65),
          annotations=c(
            lapply(seq_along(sexes),function(i) list(x=c(.22,.78)[i],y=1.16,xref="paper",yref="paper",
              text=paste0(sexes[i]," (n=",d2_num(totals$total_n[match(sexes[i],totals$sex_lab)]),")"),
              showarrow=FALSE)),
            lapply(seq_along(sexes),function(i) list(x=thresholds[i],y=1,xref=if(i==1) "x" else "x2",yref="paper",
              text=paste0("AI ",format(thresholds[i],big.mark=",")," mL"),
              showarrow=FALSE,yanchor="bottom",yshift=5))))
    })
    age_bar <- function(metric,ylabel,pct=FALSE) {
      d<-period_data();d$value<-d[[metric]]
      plot_ly(d,x=~age_band,y=~value,color=~sex_lab,colors=c(D2_BLUE,D2_GREEN),type="bar",text=~paste0("n=",n),hoverinfo="x+y+text+name") |> d2_layout("연령대",ylabel,percent=pct) |> layout(barmode="group",yaxis=list(rangemode="tozero",range=if(pct)c(0,1)else NULL,tickformat=if(pct)".0%"else NULL))
    }
    output$low_age <- renderPlotly(age_bar("low_rate","AI 미달 비율",TRUE))
    output$age_table <- renderTable({period_data() |> transmute(성별=sex_lab,연령대=age_band,표본=n,`평균 총수분(mL)`=round(mean_total),`AI 미달`=d2_pct(low_rate))},striped=TRUE,spacing="xs")
    output$scree_note <- renderText({
      d <- ann(input$analysis_year)$scree |> arrange(pc)
      paste0(input$analysis_year,"년: PC1은 ",d2_pct(d$variance[d$pc==1]),
        ", PC1–PC2는 합계 ",d2_pct(d$cumulative[d$pc==2]),
        ", 표시한 PC ",max(d$pc),"개는 합계 ",d2_pct(tail(d$cumulative,1)),
        "의 식품 섭취 변동을 설명합니다.")
    })
    output$scree <- renderPlotly({
      d <- ann(input$analysis_year)$scree |> arrange(pc)
      plot_ly(d,x=~pc,y=~variance,type="scatter",mode="lines+markers",line=list(color=D2_GREEN),
        hovertemplate="PC%{x}<br>개별 설명률: %{y:.2%}<extra></extra>") |>
        d2_layout("주성분 (PC)","개별 설명률",legend=FALSE) |>
        layout(xaxis=list(tickmode="array",tickvals=d$pc),
          yaxis=list(range=c(0,max(d$variance)*1.15),tickformat=".1%"))
    })
    output$loading <- renderPlotly({
      d <- ann(input$analysis_year)$loading |> filter(pc==input$pc) |>
        slice_max(abs(loading),n=10,with_ties=FALSE) |> arrange(loading)
      # Use feature codes as positions: different foods may share a display name.
      labels <- ifelse(nchar(d$name)>23,paste0(substr(d$name,1,22),"…"),d$name)
      plot_ly(d,x=~loading,y=~factor(var,levels=var),type="bar",orientation="h",
        marker=list(color=ifelse(d$loading<0,D2_ORANGE,D2_GREEN)),
        text=~paste0(name,"<br>코드: ",var),textposition="none",
        hovertemplate="%{text}<br>Loading: %{x:.3f}<extra></extra>") |>
        d2_layout("PC 구성 가중치 (loading)","",legend=FALSE,left=175) |>
        layout(yaxis=list(tickmode="array",tickvals=d$var,ticktext=labels),
          xaxis=list(zeroline=TRUE),title=list(text=input$pc),margin=list(t=40))
    })
    pc_group_data <- reactive({
      req(input$analysis_year)
      d <- ann(input$analysis_year)$pc_groups
      shiny::validate(shiny::need(!is.null(d) && nrow(d)>0,"집단 비교 자료가 없습니다. 분석 캐시를 다시 생성하세요."))
      d |> mutate(pc=factor(pc,levels=paste0("PC",1:3)),
                  group=factor(group,levels=c("AI 미달","AI 이상")))
    })
    output$pc_groups <- renderPlotly({
      d <- pc_group_data()
      limit <- max(.5,max(abs(d$mean_score))*1.25)
      plot_ly(d,x=~pc,y=~mean_score,color=~group,colors=c(D2_ORANGE,D2_BLUE),
        type="bar",text=~paste0(group," · ",pc,"<br>n=",format(n,big.mark=",")),textposition="none",
        hovertemplate="%{text}<br>평균 score: %{y:.3f} SD<extra></extra>") |>
        d2_layout("주성분","집단 평균 score (SD)") |>
        layout(barmode="group",yaxis=list(range=c(-limit,limit),zeroline=TRUE,
          zerolinecolor="#888888",tickformat=".2f"))
    })
    output$pc_group_note <- renderText({
      req(input$pc)
      d2_pc_group_text(pc_group_data(),input$pc,input$analysis_year)
    })
    output$score <- renderPlotly({d<-ann(input$analysis_year)$score_bins; if(!nrow(d)) return(d2_empty("표시 기준을 충족한 셀 없음"));d$value<-d$mean_water;plot_ly(d,x=~x,y=~y,type="scatter",mode="markers",size=~n,sizes=c(5,25),color=~value,colors="Blues",text=~paste0("표본: ",n,"<br>평균 물: ",round(mean_water,2),"컵<br>평균 비영 변수 수: ",round(mean_items,1)),hoverinfo="text",marker=list(opacity=.8)) |> colorbar(title="평균 물 (컵)") |> d2_layout("PC1","PC2",legend=FALSE)})
    output$item_cor <- renderText(paste0("비영 변수 수와 물의 Pearson r = ",round(ann(input$analysis_year)$item_water_cor,3)))
    output$group_heat <- renderPlotly({a<-ann(input$analysis_year);d<-a$group_load |> select(name,pc,loading) |> pivot_wider(names_from=pc,values_from=loading);z<-as.matrix(d[,c("PC1","PC2","PC3")]);labs<-paste0(a$group_var$pc," (",d2_pct(a$group_var$variance),")");plot_ly(x=labs,y=d$name,z=z,type="heatmap",zmid=0,colorscale="RdBu",zmin=-max(abs(z)),zmax=max(abs(z)),hovertemplate="%{y}<br>%{x}<br>loading=%{z:.3f}<extra></extra>") |> d2_layout("","",legend=FALSE,left=115)})
    output$pcr <- renderPlotly({d<-ann(input$analysis_year)$pcr_path;m<-d$m[which.min(d$mse)];plot_ly(d,x=~m,y=~mse,type="scatter",mode="lines+markers",line=list(color=D2_GREEN)) |> d2_layout("PC 개수","CV MSE (컵²)",legend=FALSE) |> layout(shapes=list(list(type="line",x0=m,x1=m,y0=0,y1=1,yref="paper",line=list(color=D2_ORANGE,dash="dash"))))})
    output$cv_table <- renderTable({ann(input$analysis_year)$cv |> transmute(모델=model,`CV MSE`=round(mse,3),`사용 변수/PC 수`=n_vars,`Null 대비 개선`=d2_pct(improve))},striped=TRUE,spacing="xs")
    output$cv_note <- renderText({d<-ann(input$analysis_year)$cv |> filter(!model%in%c("Null","Demographics"));b<-d[which.min(d$mse),];paste0("식이 모델 중 최소 CV MSE: ",b$model," (평균 기준선 대비 ",d2_pct(b$improve),"). 작은 개선율은 제한적인 예측 정보를 뜻하며 개별 식품보다 식이패턴이 더 중요하다는 인과적 근거는 아닙니다.")})
    food_sel <- reactive(ann(input$analysis_year)$selected |> filter(model==input$model,rule==input$rule) |> arrange(desc(abs(coef))))
    output$selection_note <- renderText({d<-ann(input$analysis_year)$selection_n |> filter(model==input$model);paste0(input$model," · λ.min: ",d$n[d$rule=="lambda.min"],"개 / λ.1se: ",d$n[d$rule=="lambda.1se"],"개. 선택한 기준의 비영 계수: ",nrow(food_sel()),"개.")})
    output$food_coef <- renderPlotly({d<-head(food_sel(),input$food_n);if(!nrow(d))return(d2_empty("선택된 식품 없음"));d<-arrange(d,coef);d$name<-make.unique(d$name);plot_ly(d,x=~coef,y=~factor(name,levels=name),type="bar",orientation="h",marker=list(color=ifelse(d$coef<0,D2_ORANGE,D2_GREEN))) |> d2_layout("회귀계수 (컵)","",legend=FALSE,left=150)})
    output$food_table <- renderTable({head(food_sel(),input$food_n) |> transmute(코드=var,식품=name,계수=round(coef,4),식품군=ifelse(is.na(fgrp),"—",fgrp))},striped=TRUE,spacing="xs")
    output$stability_cv <- renderPlotly({d<-available()$cv_all |> filter(model!="Null");plot_ly(d,x=~model,y=~improve,color=~factor(year),colors=c(D2_ORANGE,D2_BLUE,D2_GREEN),type="bar") |> d2_layout("","평균 대비 개선율",percent=TRUE,bottom=95) |> layout(barmode="group")})
    output$stable_table <- renderTable({available()$stability |> filter(n_years>=2) |> transmute(식품=name,선택연도=years,후보연도수=eligible_years,방향일치=ifelse(same_sign,"Yes","No"),평균계수=round(mean_coef,4))},striped=TRUE,spacing="xs")
    output$group_fit <- renderPlotly({d<-available()$group_fit;lev<-d |> group_by(name) |> summarise(m=mean(estimate),.groups="drop") |> arrange(m) |> pull(name);d$name<-factor(d$name,levels=lev);p<-plot_ly();for(i in seq_along(sort(unique(d$year)))) {yr<-sort(unique(d$year))[i];q<-d |> filter(year==yr);p<-add_trace(p,data=q,x=~estimate,y=as.numeric(q$name)+(i-2)*.22,type="scatter",mode="markers",name=as.character(yr),marker=list(color=c(D2_ORANGE,D2_BLUE,D2_GREEN)[i],size=7),error_x=list(type="data",symmetric=FALSE,array=q$hi-q$estimate,arrayminus=q$estimate-q$lo,visible=TRUE),text=~as.character(name),hoverinfo="text+x+name")};p |> d2_layout("회귀계수 (컵)","",left=115) |> layout(yaxis=list(tickmode="array",tickvals=seq_along(lev),ticktext=lev),shapes=list(list(type="line",x0=0,x1=0,y0=0,y1=1,yref="paper",line=list(color="#7f7f7f",dash="dash"))))})
  })
}
