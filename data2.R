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
d2_panel <- function(title,...,note=NULL) div(h4(title),...,if(!is.null(note)) p(class="help-block",note))
d2_why <- function(q,why) tagList(h3(q),p(why))
d2_plot <- function(id,height="350px") plotlyOutput(id,height=height)
d2_kpi <- function(label,id,ns) p(strong(paste0(label,": ")),textOutput(ns(id),inline=TRUE))
d2_table <- function(id) div(class="table-responsive",tableOutput(id))
# Use Shiny's Bootstrap grid so the parent app controls the theme.
d2_row <- function(...) {
  items <- list(...)
  fluidRow(lapply(items,function(item) column(12 / length(items),item)))
}

data2UI <- function(id) {
  ns <- NS(id)
  div(class="d2-root",
    h2("노인의 수분 섭취와 식이패턴"),
    p("국민건강영양조사 2022–2024 · 65세 이상"),
    p("누가 수분 충분섭취량에 미달하는가? 전반적인 식이패턴과 개별 식품 중 무엇이 물 섭취량과 관련되며, 그 관계는 다른 연도에도 반복되는가?"),
    uiOutput(ns("status")),
    d2_row(d2_kpi("3개년 EDA 표본", "kpi_n",ns),d2_kpi("하루 물 중앙값", "kpi_water",ns),
        d2_kpi("AI 미달 비율 · 가중", "kpi_low",ns),d2_kpi("80+ AI 미달 · 가중", "kpi_old",ns)),
    d2_panel("핵심 발견",uiOutput(ns("summary")),note="AI 미달은 하루 관측 섭취량의 기준 비교이며, 개인의 실제 수분 부족이나 탈수를 진단하지 않습니다."),
    tabsetPanel(id=ns("section"),type="tabs",
      tabPanel("1. 데이터",value="data",
        d2_why("왜 고차원 분석이 필요한가?","65세 이상 개인의 24시간 회상법(24RC) 식사 기록을 연도별 개인 × 식품 행렬로 변환합니다."),
        d2_panel("Long → Wide",tags$ol(tags$li(strong("Long: "),"개인 × 먹은 음식 기록"),tags$li(strong("정제: "),"65세 이상 · 물/24RC 응답 · 희귀 변수 제거"),tags$li(strong("Wide: "),"행: 개인 / 열: 재료·음식 / log1p(g)")),note="식품군(g_)은 별도 보조 분석에만 사용합니다. 미섭취는 0으로 처리하며 분산이 0인 열은 제외합니다."),
        d2_panel("연도별 n vs p",d2_table(ns("dim_table")),note="p는 f_ 및 d_ 변수 수입니다. p > n 여부는 실제 행렬을 기준으로 확인합니다."),
        d2_panel("왜 결과변수를 두 가지로 나누는가?",p(strong("EDA · 총수분(mL): "),"물(컵 × 200) + 식품 수분(중복 가능 차류 제외). 팀 자료 기준 남성 2,100 / 여성 1,800 mL 미만을 AI 미달로 정의."),p(strong("모델 · 물(컵): "),"총수분에는 설명변수인 식품 자체의 수분이 포함되므로 기계적 상관을 줄이기 위해 물을 결과변수로 사용합니다."),p(class="help-block","물 섭취량(N_WAT_C)은 생수뿐 아니라 보리차·결명자차·옥수수차 등을 포함합니다. 중복 가능성을 줄이기 위해 보리차 재료 코드(15070) 및 물로 명시된 기록을 식품 수분과 모델 입력에서 제외했습니다. 이 코드는 다른 무가당 차류에도 사용되므로 보수적인 제외 기준입니다. 조리 시 추가된 물은 자료에 포함되지 않아 총수분은 이를 제외한 추정치입니다."))),
      tabPanel("2. 현황",value="eda",
        d2_why("누가 충분섭취량에 미달하는가?","전체 분포를 보고 성별·연령대별 차이를 탐색합니다. 이 단계는 총수분 AI 미달 집단을 이해하는 데 초점을 둡니다."),
        d2_row(selectInput(ns("period"),"EDA 기간",choices=c("2022–2024 통합"="All","2022","2023","2024"),selected="All"),radioButtons(ns("age_band"),"연령 구간",choices=c("5세 단위"="age5","65–74 / 75+"="age2"),inline=TRUE)),
        d2_panel("물 섭취량 분포",d2_plot(ns("water_hist")),note="자기보고 컵 수는 5컵, 10컵 등 어림 응답에 몰릴 수 있습니다."),
        d2_panel("성별 총수분 섭취량 분포",d2_plot(ns("total_hist"),"390px"),note="막대는 각 성별 전체 표본 중 해당 200 mL 구간에 속한 비율입니다(비가중). 두 그래프의 축 범위는 같습니다. 점선은 성별 충분섭취량 기준입니다. 5명 미만 구간은 표시하지 않아 막대 비율의 합은 100%보다 작을 수 있습니다."),
        d2_row(d2_panel("성별·연령별 AI 미달 비율",d2_plot(ns("low_age")),note="영양조사 가중치를 적용한 기술적 비율."),d2_panel("성별·연령별 평균 총수분",d2_plot(ns("mean_age")),note="가중 평균, 단위 mL/day.")),
        d2_panel("연도별 AI 미달 비율",d2_plot(ns("trend"),"300px"),note="복합표본 층화·집락을 반영한 신뢰구간은 제공하지 않습니다. 연도별 차이의 유의성을 단정하지 않습니다."),
        d2_panel("선택한 기간의 세부 요약",d2_table(ns("age_table")))),
      tabPanel("3. 식이패턴",value="pca",
        d2_why("음수량은 전반적인 식이패턴과 관련되는가?","2,000개 안팎의 식품 변수를 주성분으로 요약하고, 각 PC의 해석 및 물 섭취와의 관계를 확인합니다."),
        d2_row(selectInput(ns("analysis_year"),"고차원 분석 연도",choices=2022:2024,selected=2024),selectInput(ns("pc"),"주성분",choices=paste0("PC",1:3)),sliderInput(ns("load_n"),"표시할 주요 식품 수",min=5,max=10,value=10,step=5)),
        d2_panel("PCA 설명률",textOutput(ns("scree_note")),
          d2_row(d2_panel("개별 PC 설명률 (Scree plot)",d2_plot(ns("scree"),"300px")),
                 d2_panel("PC 개수별 누적 설명률",d2_plot(ns("scree_cumulative"),"300px"))),
          note="왼쪽은 PC 하나가, 오른쪽은 PC1부터 해당 PC까지 합쳐서 설명하는 비율입니다. 세로축 범위는 서로 다릅니다. 분모는 표준화된 전체 식품 변수의 분산이며, 물 섭취량의 예측 정확도를 뜻하지 않습니다."),
        d2_panel("PC loading: 주성분을 구성하는 주요 식품",d2_plot(ns("loading"),"440px"),note="막대가 길수록 선택한 PC를 구성하는 가중치의 절댓값이 큽니다. 양수·음수는 PC 내 방향이며 물 섭취와의 관계를 뜻하지 않습니다. PC 부호는 임의적이고 연도별 PC도 서로 다릅니다. 전체 식품명과 코드는 막대에 마우스를 올리면 볼 수 있습니다."),
        d2_panel("PC1 × PC2 score 분포",radioButtons(ns("score_color"),"색상",choices=c("평균 물 컵"="mean_water","평균 비영(非零) 변수 수"="mean_items"),inline=TRUE),d2_plot(ns("score"),"410px"),note="개별 점 대신 집계 셀로 시각화. 원 크기 = 셀 인원, 색 = 평균. 작은 셀은 제외합니다."),
        d2_panel("PC와 물·식품 다양성 지표",d2_plot(ns("cor")),textOutput(ns("item_cor")),note="비영 변수 수는 재료와 음식 변수를 함께 세므로 실제 반찬 가짓수와 같지 않습니다."),
        d2_panel("보조 분석: 식품군 PCA loading",d2_plot(ns("group_heat"),"560px"),note="식품군 수준의 PCA는 해석 보조용이며 고차원 분석 자체는 아닙니다.")),
      tabPanel("4. 모델 비교",value="cv",
        d2_why("식이 정보는 물 섭취를 얼마나 설명하는가?","같은 10-fold 교차검증에서 평균 기준선, 인구학 변수 기준선, PCR 및 정규화 회귀를 비교합니다."),
        selectInput(ns("cv_year"),"분석 연도",choices=2022:2024,selected=2024),
        d2_row(d2_panel("PCR: PC 개수별 CV MSE",d2_plot(ns("pcr"))),d2_panel("모델별 CV MSE",d2_plot(ns("model_cv")))),
        d2_panel("모델별 기준선 대비 개선",d2_table(ns("cv_table")),textOutput(ns("cv_note")),note="MSE 단위는 컵². 동일 CV로 튜닝과 비교를 하므로 독립적인 최종 성능 추정은 아닙니다. 희귀 변수 필터는 팀의 전처리 결과를 사용합니다.")),
      tabPanel("5. 주요 식품",value="foods",
        d2_why("구체적으로 어떤 식품이 물 섭취와 관련되는가?","LASSO와 Elastic net이 선택한 식품을 탐색하고 규제 강도에 따른 변수 수 차이를 살펴봅니다."),
        d2_row(selectInput(ns("food_year"),"분석 연도",choices=2022:2024,selected=2024),selectInput(ns("model"),"모델",choices=c("LASSO","Elastic net")),radioButtons(ns("rule"),"λ 선택",choices=c("최소 CV 오차"="lambda.min","1-SE (보수적)"="lambda.1se"),inline=TRUE),sliderInput(ns("food_n"),"표시할 최대 식품 수",min=5,max=30,value=15,step=5)),
        div(textOutput(ns("selection_note"))),
        d2_row(d2_panel("선택 식품 회귀계수",d2_plot(ns("food_coef"),"560px"),note="양수: 물 섭취와 양의 관련. 음수: 음의 관련. 단위는 log1p(섭취 g) 1단위당 컵."),d2_panel("λ별 CV 오차",d2_plot(ns("lambda"),"400px"),note="실선/점선은 최소 오차 및 1-SE 기준. 1-SE는 더 강한 규제를 선택하는 경향이 있습니다.")),
        d2_panel("선택 식품 상세",d2_table(ns("food_table")),note="개별 식품 선택은 희소성과 변수 간 상관관계에 민감합니다. 다음 단계에서 연도별 안정성을 확인합니다.")),
      tabPanel("6. 검증",value="validation",
        d2_why("발견한 관계는 다른 연도·인구학적 보정에서도 남는가?","2022–2024년 독립 반복 및 성별·나이 보정을 통해 단일 연도 결과를 과해석하지 않도록 합니다."),
        selectInput(ns("adj_year"),"보정 결과 연도",choices=2022:2024,selected=2024),
        d2_panel("성별·나이 보정 전후 LASSO",d2_plot(ns("adjusted"),"510px"),textOutput(ns("demo_coef")),note="비선택 계수는 그림에서 0으로 표시합니다. 보정 전후 각각 λ.min을 사용하므로 변화는 교란뿐 아니라 튜닝 차이도 반영합니다."),
        d2_row(d2_panel("연도별 CV 개선율",d2_plot(ns("stability_cv"),"390px"),note="양수는 평균 예측보다 오차가 작음. 음수는 더 큼."),d2_panel("LASSO 선택 안정성",d2_plot(ns("stability_count"),"390px"),note="연도별 후보 식품이 다를 수 있으므로 실제 후보에 존재한 연도 수도 함께 확인합니다.")),
        d2_panel("2개 연도 이상 선택된 식품",d2_table(ns("stable_table"))),
        d2_panel("식품군별 연도 반복 회귀",d2_plot(ns("group_fit"),"730px"),note="모든 식품군과 성별·나이를 함께 포함한 비가중 OLS의 탐색적 95% 신뢰구간. 복합표본·다중비교 보정 없음.")),
      tabPanel("7. 결론",value="conclusion",
        d2_why("이 분석에서 확인한 세 가지 결론","수분 충분섭취량 기준 미달은 고령층에서 더 흔합니다. 식사 정보만으로 물 섭취량을 예측하기는 어렵지만, 일부 식품군에서는 같은 방향의 관계가 반복됩니다."),
        uiOutput(ns("conclusion")),
        d2_panel("제언",tags$ol(
          tags$li(strong("후기 노인에게 우선 안내: "),"75세 이상, 특히 80세 이상을 수분 섭취 현황 확인과 안내의 우선 대상으로 제안합니다. 이는 이 자료에서 기준 미달 비율이 높은 집단에 근거한 제안입니다."),
          tags$li(strong("식사 메뉴보다 실제 물 섭취 습관을 직접 확인: "),"식품 섭취 종류가 적은 사람에게도 식사와 함께 물 섭취량을 묻습니다. 반찬 수를 늘리면 물 섭취가 늘어난다는 효과는 이번 분석으로 확인되지 않았습니다."),
          tags$li(strong("물과 음료를 구분해 확인: "),"커피 등 음료와 물을 각각 얼마나 마시는지 기록하고 안내합니다. 음료도 수분에 기여하므로, 음료를 통한 수분을 무시하거나 이번 결과를 대체 효과의 증거로 사용하지 않습니다."))),
        d2_panel("한계 및 해석 범위",tags$ul(tags$li("횡단면 자료이므로 인과관계는 판단할 수 없습니다."),tags$li("24RC 하루 기록과 자기보고 물은 장기적인 평소 섭취를 완전히 반영하지 않습니다."),tags$li("물과 겹칠 수 있는 차류를 보수적으로 제외했으며, 조리수도 미포함이므로 총수분은 과소 추정될 수 있습니다."),tags$li("AI 미달은 실제 부족·탈수 유병률이 아닙니다."),tags$li("고차원 모델은 비가중 탐색 분석이며 CV 튜닝과 평가가 분리되지 않았습니다."),tags$li("희귀 식품, 재료·음식 중복 표현, 복합표본 및 미측정 교란변수에 유의해야 합니다.")),p(class="help-block","자료: 국민건강영양조사 KNHANES 2022–2024, 65세 이상. KDRIs 기준은 팀 분석 문서의 설정을 사용.")))
    )
  )
}

# Keep plot spacing and labels; use Plotly defaults for fonts and backgrounds.
d2_layout <- function(p,x="",y="",percent=FALSE,legend=TRUE,left=65,bottom=65) {
  p |> layout(showlegend=legend,
    margin=list(l=left,r=22,t=12,b=bottom),
    xaxis=list(title=x,automargin=TRUE),
    yaxis=list(title=y,tickformat=if(percent) ".0%" else NULL,automargin=TRUE),
    legend=list(orientation="h",x=0,y=-.22)) |>
    config(displaylogo=FALSE,modeBarButtonsToRemove=c("select2d","lasso2d"),responsive=TRUE)
}
d2_empty <- function(message) { plot_ly() |> layout(xaxis=list(visible=FALSE),yaxis=list(visible=FALSE),annotations=list(list(text=message,x=.5,y=.5,xref="paper",yref="paper",showarrow=FALSE))) |> config(displayModeBar=FALSE) }
d2_pct <- function(x) ifelse(is.finite(x),sprintf("%.1f%%",100*x),"—")
d2_num <- function(x,digits=0) ifelse(is.finite(x),formatC(x,format="f",digits=digits,big.mark=","),"—")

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
    output$kpi_n <- renderText(d2_num(stats_all()$n))
    output$kpi_water <- renderText(paste0(d2_num(stats_all()$median_cup,1),"컵"))
    output$kpi_low <- renderText(d2_pct(stats_all()$low_rate))
    output$kpi_old <- renderText(old_rate())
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
    output$summary <- renderUI({i<-insights();tags$ul(tags$li(i$a),tags$li(i$b),tags$li(i$c))})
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
      tagList(
        d2_panel("1. 고령층일수록 수분 충분섭취량 기준 미달 비율이 높다",tags$ul(
          tags$li(strong(paste0("65세 이상 전체 ",d2_pct(stats_all()$low_rate),"가 기준 미달. ")),
            "80세 이상은 ",old_rate(),"로 남녀 모두 약 10명 중 8명입니다. 비율은 영양조사 가중치를 적용했습니다."),
          tags$li("65–69 → 70–74 → 75–79 → 80+ 순서의 기준 미달 비율: ",age_rates,". 연령대가 높을수록 비율이 높습니다."),
          tags$li("80세 이상은 65–69세보다 하루 평균 총수분이 ",age_gap," 적습니다(성별 내 비교, 가중 평균)."),
          tags$li(latest,"년 식품 변수를 포함한 보정 LASSO에서는 나이 1세 증가당 ",sprintf("%+.2f",demo["age"]),
            "컵/일, 여성은 남성 대비 ",sprintf("%+.2f",demo["sex"]),"컵/일의 관련성이 나타났습니다. 개인이 나이 들면서 감소하는 양을 추적한 결과는 아닙니다.")),
          note="분석에 적용한 기준은 남성 2,100 / 여성 1,800 mL입니다. 총수분은 조리수 미포함·중복 가능 차류 제외 추정치이며, 기준 미달은 실제 수분 부족이나 탈수 진단이 아닙니다."),
        d2_panel("2. 식사 정보만으로 물 섭취량을 예측하는 데는 한계가 있다",tags$ul(
          tags$li(strong("PCR의 평균 예측 대비 오차 개선율: "),pcr_results,". 양수는 개선, 음수는 악화이며 연도별 결과가 일관되지 않습니다."),
          tags$li(baseline_note),tags$li(i$c," 선택 여부는 LASSO의 최소 CV 오차 기준입니다."),
          tags$li(conservative_note))),
        d2_panel("3. 일부 식품군에서는 같은 방향의 관련성이 반복된다",tags$ul(
          tags$li(positive_note),tags$li(stable_note),tags$li(beverage_note),tags$li(diversity_note)))
      )
    })
    output$dim_table <- renderTable({available()$dims |> transmute(연도=year,개인=n,재료=ingredients,음식=dishes,p=p,`p/n`=round(p/n,2),`0 비율`=d2_pct(sparsity),`p > n`=ifelse(p_gt_n,"Yes","No"))},striped=TRUE,spacing="xs")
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
          xaxis2=list(title="총수분 (mL/day)",range=x_range,automargin=TRUE),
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
    output$mean_age <- renderPlotly(age_bar("mean_total","총수분 (mL/day)"))
    output$trend <- renderPlotly({d<-available()$eda$trend;plot_ly(d,x=~factor(year),y=~low_rate,color=~sex_lab,colors=c(D2_BLUE,D2_GREEN),type="scatter",mode="lines+markers") |> d2_layout("연도","AI 미달 비율",percent=TRUE) |> layout(yaxis=list(range=c(0,1),tickformat=".0%"))})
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
    output$scree_cumulative <- renderPlotly({
      d <- ann(input$analysis_year)$scree |> arrange(pc)
      plot_ly(d,x=~pc,y=~cumulative,type="scatter",mode="lines+markers",line=list(color=D2_BLUE),
        hovertemplate="PC1–PC%{x}<br>누적 설명률: %{y:.2%}<extra></extra>") |>
        d2_layout("포함한 PC 개수","누적 설명률",legend=FALSE) |>
        layout(xaxis=list(tickmode="array",tickvals=d$pc),
          yaxis=list(range=c(0,min(1,max(d$cumulative)*1.15)),tickformat=".1%"))
    })
    output$loading <- renderPlotly({
      d <- ann(input$analysis_year)$loading |> filter(pc==input$pc) |>
        slice_max(abs(loading),n=input$load_n,with_ties=FALSE) |> arrange(loading)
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
    output$score <- renderPlotly({d<-ann(input$analysis_year)$score_bins; if(!nrow(d)) return(d2_empty("표시 기준을 충족한 셀 없음"));d$value<-d[[input$score_color]];plot_ly(d,x=~x,y=~y,type="scatter",mode="markers",size=~n,sizes=c(5,25),color=~value,colors="Blues",text=~paste0("표본: ",n,"<br>평균 물: ",round(mean_water,2),"컵<br>평균 비영 변수 수: ",round(mean_items,1)),hoverinfo="text",marker=list(opacity=.8)) |> colorbar(title=if(input$score_color=="mean_water")"컵"else"변수 수") |> d2_layout("PC1","PC2",legend=FALSE)})
    output$cor <- renderPlotly({d<-head(ann(input$analysis_year)$cor,10);plot_ly(d,x=~pc,y=~water,type="bar",name="물",marker=list(color=D2_BLUE)) |> add_bars(y=~items,name="비영 변수 수",marker=list(color=D2_GREEN)) |> d2_layout("PC","Pearson r") |> layout(barmode="group",yaxis=list(range=c(-1,1)))})
    output$item_cor <- renderText(paste0("비영 변수 수와 물의 Pearson r = ",round(ann(input$analysis_year)$item_water_cor,3)))
    output$group_heat <- renderPlotly({a<-ann(input$analysis_year);d<-a$group_load |> select(name,pc,loading) |> pivot_wider(names_from=pc,values_from=loading);z<-as.matrix(d[,c("PC1","PC2","PC3")]);labs<-paste0(a$group_var$pc," (",d2_pct(a$group_var$variance),")");plot_ly(x=labs,y=d$name,z=z,type="heatmap",zmid=0,colorscale="RdBu",zmin=-max(abs(z)),zmax=max(abs(z)),hovertemplate="%{y}<br>%{x}<br>loading=%{z:.3f}<extra></extra>") |> d2_layout("","",legend=FALSE,left=115)})
    output$pcr <- renderPlotly({d<-ann(input$cv_year)$pcr_path;m<-d$m[which.min(d$mse)];plot_ly(d,x=~m,y=~mse,type="scatter",mode="lines+markers",line=list(color=D2_GREEN)) |> d2_layout("PC 개수","CV MSE (컵²)",legend=FALSE) |> layout(shapes=list(list(type="line",x0=m,x1=m,y0=0,y1=1,yref="paper",line=list(color=D2_ORANGE,dash="dash"))))})
    output$model_cv <- renderPlotly({d<-ann(input$cv_year)$cv;plot_ly(d,x=~factor(model,levels=model),y=~mse,type="bar",marker=list(color=ifelse(d$model%in%c("Null","Demographics"),"#bdbdbd",D2_GREEN))) |> d2_layout("","CV MSE (컵²)",legend=FALSE,bottom=90)})
    output$cv_table <- renderTable({ann(input$cv_year)$cv |> transmute(모델=model,`CV MSE`=round(mse,3),`사용 변수/PC 수`=n_vars,`Null 대비 개선`=d2_pct(improve))},striped=TRUE,spacing="xs")
    output$cv_note <- renderText({d<-ann(input$cv_year)$cv |> filter(!model%in%c("Null","Demographics"));b<-d[which.min(d$mse),];paste0("식이 모델 중 최소 CV MSE: ",b$model," (평균 기준선 대비 ",d2_pct(b$improve),"). 작은 개선율은 제한적인 예측 정보를 뜻하며 개별 식품보다 식이패턴이 더 중요하다는 인과적 근거는 아닙니다.")})
    food_sel <- reactive(ann(input$food_year)$selected |> filter(model==input$model,rule==input$rule) |> arrange(desc(abs(coef))))
    output$selection_note <- renderText({d<-ann(input$food_year)$selection_n |> filter(model==input$model);paste0(input$model," · λ.min: ",d$n[d$rule=="lambda.min"],"개 / λ.1se: ",d$n[d$rule=="lambda.1se"],"개. 선택한 기준의 비영 계수: ",nrow(food_sel()),"개.")})
    output$food_coef <- renderPlotly({d<-head(food_sel(),input$food_n);if(!nrow(d))return(d2_empty("선택된 식품 없음"));d<-arrange(d,coef);d$name<-make.unique(d$name);plot_ly(d,x=~coef,y=~factor(name,levels=name),type="bar",orientation="h",marker=list(color=ifelse(d$coef<0,D2_ORANGE,D2_GREEN))) |> d2_layout("회귀계수 (컵)","",legend=FALSE,left=150)})
    output$lambda <- renderPlotly({d<-ann(input$food_year)$paths |> filter(model==input$model);plot_ly(d,x=~log(lambda),y=~mse,type="scatter",mode="lines+markers",line=list(color=D2_GREEN),error_y=list(type="data",array=d$se,visible=TRUE,color="#bdbdbd",thickness=1)) |> d2_layout("log(λ)","CV MSE",legend=FALSE) |> layout(shapes=lapply(seq_len(2),function(i){v<-log(c(d$lambda_min[1],d$lambda_1se[1])[i]);list(type="line",x0=v,x1=v,y0=0,y1=1,yref="paper",line=list(color=D2_ORANGE,dash=if(i==1)"solid"else"dash"))}))})
    output$food_table <- renderTable({head(food_sel(),input$food_n) |> transmute(코드=var,식품=name,계수=round(coef,4),식품군=ifelse(is.na(fgrp),"—",fgrp))},striped=TRUE,spacing="xs")
    output$adjusted <- renderPlotly({d<-ann(input$adj_year)$adjusted |> mutate(before=coalesce(before,0),after=coalesce(after,0),importance=pmax(abs(before),abs(after))) |> slice_max(importance,n=20,with_ties=FALSE) |> arrange(importance);if(!nrow(d))return(d2_empty("선택된 식품 없음"));d$name<-make.unique(d$name);plot_ly(d,x=~before,y=~factor(name,levels=name),type="bar",orientation="h",name="보정 전",marker=list(color=D2_BLUE)) |> add_bars(x=~after,name="보정 후",marker=list(color=D2_GREEN)) |> d2_layout("회귀계수 (컵)","",left=150) |> layout(barmode="group")})
    output$demo_coef <- renderText({b<-ann(input$adj_year)$demo_coef;paste0("보정 모형: 여성(남성 대비) ",round(b["sex"],3),"컵, 나이 1세 증가당 ",round(b["age"],3),"컵의 관련성.")})
    output$stability_cv <- renderPlotly({d<-available()$cv_all |> filter(model!="Null");plot_ly(d,x=~model,y=~improve,color=~factor(year),colors=c(D2_ORANGE,D2_BLUE,D2_GREEN),type="bar") |> d2_layout("","평균 대비 개선율",percent=TRUE,bottom=95) |> layout(barmode="group")})
    output$stability_count <- renderPlotly({d<-available()$stability |> count(n_years,name="n") |> complete(n_years=1:3,fill=list(n=0));plot_ly(d,x=~factor(n_years),y=~n,type="bar",marker=list(color=D2_GREEN)) |> d2_layout("선택된 연도 수","식품·음식 수",legend=FALSE)})
    output$stable_table <- renderTable({available()$stability |> filter(n_years>=2) |> transmute(식품=name,선택연도=years,후보연도수=eligible_years,방향일치=ifelse(same_sign,"Yes","No"),평균계수=round(mean_coef,4))},striped=TRUE,spacing="xs")
    output$group_fit <- renderPlotly({d<-available()$group_fit;lev<-d |> group_by(name) |> summarise(m=mean(estimate),.groups="drop") |> arrange(m) |> pull(name);d$name<-factor(d$name,levels=lev);p<-plot_ly();for(i in seq_along(sort(unique(d$year)))) {yr<-sort(unique(d$year))[i];q<-d |> filter(year==yr);p<-add_trace(p,data=q,x=~estimate,y=as.numeric(q$name)+(i-2)*.22,type="scatter",mode="markers",name=as.character(yr),marker=list(color=c(D2_ORANGE,D2_BLUE,D2_GREEN)[i],size=7),error_x=list(type="data",symmetric=FALSE,array=q$hi-q$estimate,arrayminus=q$estimate-q$lo,visible=TRUE),text=~as.character(name),hoverinfo="text+x+name")};p |> d2_layout("회귀계수 (컵)","",left=115) |> layout(yaxis=list(tickmode="array",tickvals=seq_along(lev),ticktext=lev),shapes=list(list(type="line",x0=0,x1=0,y0=0,y1=1,yref="paper",line=list(color="#7f7f7f",dash="dash"))))})
  })
}
