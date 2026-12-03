# Data 2 | reusable Shiny module. No model fitting or raw data reads here.
# source("data2.R"); d2 <- data2Load("data2_cache.rds")
# UI: tabPanel("Data 2", data2UI("data2")); server: data2Server("data2", d2)
library(shiny)
library(plotly)
library(dplyr)
library(tidyr)

D2_NAVY <- "#17364B"; D2_TEAL <- "#087E83"; D2_ORANGE <- "#D46A37"; D2_BLUE <- "#437AA6"
D2_AGE <- c("65–69","70–74","75–79","80+")
data2Load <- function(path="data2_cache.rds") {
  if (!file.exists(path)) return(NULL)
  x <- readRDS(path)
  if (!identical(x$version,1L)) stop("Data 2 cache version mismatch. Run prepare_data2.R again.")
  x
}
d2_panel <- function(title,...,note=NULL) div(class="d2-card",h4(title),...,if(!is.null(note)) p(class="d2-note",note))
d2_why <- function(q,why) div(class="d2-question",h3(q),p(why))
d2_plot <- function(id,height="350px") plotlyOutput(id,height=height)
d2_kpi <- function(label,id,ns) div(class="d2-kpi",span(label),textOutput(ns(id),inline=TRUE))
d2_table <- function(id) div(class="d2-table",tableOutput(id))

data2UI <- function(id) {
  ns <- NS(id)
  div(class="d2-root",
    tags$style(HTML("
      .d2-root{--ink:#17364b;--teal:#087e83;--line:#dce6e8;color:var(--ink);font-family:system-ui,'Noto Sans KR',sans-serif;max-width:1400px;margin:auto;padding:12px 8px 28px}
      .d2-root .d2-hero{background:#17364b;color:#fff;padding:25px 30px;border-radius:14px;margin-bottom:16px}
      .d2-root .d2-eyebrow{font-size:12px;letter-spacing:.13em;color:#9edcdb;font-weight:700}
      .d2-root .d2-hero h2{font-size:29px;font-weight:750;margin:8px 0 10px;color:#fff}
      .d2-root .d2-hero p{max-width:900px;line-height:1.65;margin:0;color:#e3f1f1}
      .d2-root .d2-kpis{display:grid;grid-template-columns:repeat(4,minmax(0,1fr));gap:10px;margin:12px 0 16px}
      .d2-root .d2-kpi{background:#f4f8f8;border:1px solid #dce6e8;border-radius:11px;padding:15px;display:flex;flex-direction:column;gap:6px}
      .d2-root .d2-kpi span{font-size:12px;color:#456273}.d2-root .d2-kpi .shiny-text-output{font-size:25px;font-weight:750;color:#087e83}
      .d2-root .d2-card{border:1px solid #dce6e8;border-radius:11px;background:#fff;padding:16px 18px;margin:12px 0;min-width:0}
      .d2-root .d2-card h4{font-size:17px;font-weight:700;margin:0 0 10px}.d2-root .d2-card p{line-height:1.65}
      .d2-root .d2-note{font-size:12px;color:#526a77;margin:7px 0 0;line-height:1.55}
      .d2-root .d2-question{border-left:4px solid #087e83;padding:4px 15px;margin:20px 0 12px}.d2-root .d2-question h3{font-size:21px;margin:4px 0 8px;font-weight:700}.d2-root .d2-question p{margin:0;line-height:1.6;color:#456273}
      .d2-root .d2-grid{display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:12px}.d2-root .d2-grid>.d2-card{margin:4px 0}
      .d2-root .d2-controls{display:flex;gap:16px;flex-wrap:wrap;align-items:flex-end}.d2-root .d2-controls .form-group{margin-bottom:5px;min-width:160px}
      .d2-root .d2-callout{background:#eaf4f3;padding:12px 16px;border-radius:8px;line-height:1.6;margin:10px 0}
      .d2-root .d2-warning{background:#fff4e4;color:#71431a;padding:12px;border-radius:8px;margin:8px 0;line-height:1.6}
      .d2-root .nav-pills>li.active>a,.d2-root .nav-pills>li.active>a:focus{background:#087e83;color:white}.d2-root .nav-pills>li>a{color:#17364b;font-weight:600}
      .d2-root .d2-table{overflow-x:auto}.d2-root .d2-table table{font-size:13px;white-space:nowrap;width:100%}
      .d2-root .d2-flow{display:flex;gap:10px;align-items:center;flex-wrap:wrap}.d2-root .d2-flow>div{flex:1;min-width:145px;background:#f2f7f7;border-radius:8px;padding:14px;line-height:1.7}
      @media(max-width:780px){.d2-root .d2-grid{grid-template-columns:1fr}.d2-root .d2-kpis{grid-template-columns:repeat(2,minmax(0,1fr))}.d2-root .d2-hero h2{font-size:23px}}
    ")),
    div(class="d2-hero",div(class="d2-eyebrow","DATA 2 / KNHANES 2022–2024 / AGES 65+"),
        h2("Beyond Water: 노인의 수분 섭취와 식이패턴"),
        p("누가 수분 충분섭취량에 미달하는가? 전반적인 식이패턴과 개별 식품 중 무엇이 맹물 섭취량과 관련되며, 그 관계는 다른 연도에도 반복되는가?")),
    uiOutput(ns("status")),
    div(class="d2-kpis",d2_kpi("3개년 EDA 표본", "kpi_n",ns),d2_kpi("하루 맹물 중앙값", "kpi_water",ns),
        d2_kpi("AI 미달 비율 · 가중", "kpi_low",ns),d2_kpi("80+ AI 미달 · 가중", "kpi_old",ns)),
    d2_panel("핵심 발견",uiOutput(ns("summary")),note="AI 미달은 하루 관측 섭취량의 기준 비교이며, 개인의 실제 수분 부족이나 탈수를 진단하지 않습니다."),
    tabsetPanel(id=ns("section"),type="pills",
      tabPanel("1. 데이터",value="data",
        d2_why("왜 고차원 분석이 필요한가?","65세 이상 개인의 24시간 회상법(24RC) 식사 기록을 연도별 개인 × 식품 행렬로 변환합니다."),
        d2_panel("Long → Wide",div(class="d2-flow",div(strong("01 · Long"),br(),"개인 × 먹은 음식 기록"),span("→"),div(strong("02 · 정제"),br(),"65세 이상 · 맹물/24RC 응답 · 희귀 변수 제거"),span("→"),div(strong("03 · Wide"),br(),"행: 개인 / 열: 재료·음식 / log1p(g)")),note="식품군(g_)은 별도 보조 분석에만 사용합니다. 미섭취는 0으로 처리하며 분산이 0인 열은 제외합니다."),
        d2_panel("연도별 n vs p",d2_plot(ns("dimensions"),"320px"),d2_table(ns("dim_table")),note="p는 f_ 및 d_ 변수 수입니다. p > n 여부는 실제 행렬을 기준으로 확인합니다."),
        d2_panel("왜 결과변수를 두 가지로 나누는가?",p(strong("EDA · 총수분(mL): "),"맹물(컵 × 200) + 음식·음료 속 수분. 팀 자료 기준 남성 2,100 / 여성 1,800 mL 미만을 AI 미달로 정의."),p(strong("모델 · 맹물(컵): "),"총수분에는 설명변수인 식품 자체의 수분이 포함되므로 기계적 상관을 줄이기 위해 맹물을 결과변수로 사용합니다."),p(class="d2-note","팀의 변수 정의 및 KDRIs 적용 기준은 원자료 이용지침과 최종 대조해야 합니다."))),
      tabPanel("2. 현황",value="eda",
        d2_why("누가 충분섭취량에 미달하는가?","전체 분포를 보고 성별·연령대별 차이를 탐색합니다. 이 단계는 총수분 AI 미달 집단을 이해하는 데 초점을 둡니다."),
        div(class="d2-controls",selectInput(ns("period"),"EDA 기간",choices=c("2022–2024 통합"="All","2022","2023","2024"),selected="All"),radioButtons(ns("age_band"),"연령 구간",choices=c("5세 단위"="age5","65–74 / 75+"="age2"),inline=TRUE)),
        div(class="d2-grid",d2_panel("맹물 섭취량 분포",d2_plot(ns("water_hist")),note="자기보고 컵 수는 5컵, 10컵 등 어림 응답에 몰릴 수 있습니다."),d2_panel("총수분 섭취량 분포",d2_plot(ns("total_hist")),note="점선은 성별 충분섭취량. 분포는 비가중 표본 빈도입니다.")),
        div(class="d2-grid",d2_panel("성별·연령별 AI 미달 비율",d2_plot(ns("low_age")),note="영양조사 가중치를 적용한 기술적 비율."),d2_panel("성별·연령별 평균 총수분",d2_plot(ns("mean_age")),note="가중 평균, 단위 mL/day.")),
        d2_panel("연도별 AI 미달 비율",d2_plot(ns("trend"),"300px"),note="복합표본 층화·집락을 반영한 신뢰구간은 제공하지 않습니다. 연도별 차이의 유의성을 단정하지 않습니다."),
        d2_panel("선택한 기간의 세부 요약",d2_table(ns("age_table")))),
      tabPanel("3. 식이패턴",value="pca",
        d2_why("음수량은 전반적인 식이패턴과 관련되는가?","2,000개 안팎의 식품 변수를 주성분으로 요약하고, 각 PC의 해석 및 물 섭취와의 관계를 확인합니다."),
        div(class="d2-controls",selectInput(ns("analysis_year"),"고차원 분석 연도",choices=2022:2024,selected=2024),selectInput(ns("pc"),"Loading 주성분",choices=paste0("PC",1:3)),sliderInput(ns("load_n"),"상위 loading 개수",min=5,max=20,value=10,step=5)),
        div(class="d2-grid",d2_panel("Scree plot",d2_plot(ns("scree")),note="표준화된 전체 변수 분산 대비 설명 비율. 낮은 비율이면 소수 PC 요약에 한계가 있습니다."),d2_panel("PC loading",d2_plot(ns("loading"),"440px"),note="절댓값이 큰 변수로 PC를 해석합니다. PC 부호는 임의적이며 연도별 축이 반드시 동일하지 않습니다.")),
        div(class="d2-grid",d2_panel("PC1 × PC2 score 분포",radioButtons(ns("score_color"),"색상",choices=c("평균 맹물 컵"="mean_water","평균 비영(非零) 변수 수"="mean_items"),inline=TRUE),d2_plot(ns("score"),"410px"),note="개별 점 대신 집계 셀로 시각화. 원 크기 = 셀 인원, 색 = 평균. 작은 셀은 제외합니다."),d2_panel("AI 미달 vs AI 이상: PC score",d2_plot(ns("pc_groups")),note="PC 점수를 표준편차 단위로 비교한 비가중 기술통계. 총수분은 식품 수분을 포함하므로 예측 성능이나 인과 효과로 해석하지 않습니다.")),
        d2_panel("PC와 맹물·식품 다양성 지표",d2_plot(ns("cor")),textOutput(ns("item_cor")),note="비영 변수 수는 재료와 음식 변수를 함께 세므로 실제 반찬 가짓수와 같지 않습니다."),
        d2_panel("보조 분석: 식품군 PCA loading",d2_plot(ns("group_heat"),"560px"),note="식품군 수준의 PCA는 해석 보조용이며 고차원 분석 자체는 아닙니다.")),
      tabPanel("4. 모델 비교",value="cv",
        d2_why("식이 정보는 맹물 섭취를 얼마나 설명하는가?","같은 10-fold 교차검증에서 평균 기준선, 인구학 변수 기준선, PCR 및 정규화 회귀를 비교합니다."),
        selectInput(ns("cv_year"),"분석 연도",choices=2022:2024,selected=2024),
        div(class="d2-grid",d2_panel("PCR: PC 개수별 CV MSE",d2_plot(ns("pcr"))),d2_panel("모델별 CV MSE",d2_plot(ns("model_cv")))),
        d2_panel("모델별 기준선 대비 개선",d2_table(ns("cv_table")),textOutput(ns("cv_note")),note="MSE 단위는 컵². 동일 CV로 튜닝과 비교를 하므로 독립적인 최종 성능 추정은 아닙니다. 희귀 변수 필터는 팀의 전처리 결과를 사용합니다.")),
      tabPanel("5. 주요 식품",value="foods",
        d2_why("구체적으로 어떤 식품이 맹물 섭취와 관련되는가?","LASSO와 Elastic net이 선택한 식품을 탐색하고 규제 강도에 따른 변수 수 차이를 살펴봅니다."),
        div(class="d2-controls",selectInput(ns("food_year"),"분석 연도",choices=2022:2024,selected=2024),selectInput(ns("model"),"모델",choices=c("LASSO","Elastic net")),radioButtons(ns("rule"),"λ 선택",choices=c("최소 CV 오차"="lambda.min","1-SE (보수적)"="lambda.1se"),inline=TRUE),sliderInput(ns("food_n"),"표시할 최대 식품 수",min=5,max=30,value=15,step=5)),
        div(class="d2-callout",textOutput(ns("selection_note"))),
        div(class="d2-grid",d2_panel("선택 식품 회귀계수",d2_plot(ns("food_coef"),"560px"),note="양수: 맹물 섭취와 양의 관련. 음수: 음의 관련. 단위는 log1p(섭취 g) 1단위당 컵."),d2_panel("λ별 CV 오차",d2_plot(ns("lambda"),"400px"),note="실선/점선은 최소 오차 및 1-SE 기준. 1-SE는 더 강한 규제를 선택하는 경향이 있습니다.")),
        d2_panel("선택 식품 상세",d2_table(ns("food_table")),note="개별 식품 선택은 희소성과 변수 간 상관관계에 민감합니다. 다음 단계에서 연도별 안정성을 확인합니다.")),
      tabPanel("6. 검증",value="validation",
        d2_why("발견한 관계는 다른 연도·인구학적 보정에서도 남는가?","2022–2024년 독립 반복 및 성별·나이 보정을 통해 단일 연도 결과를 과해석하지 않도록 합니다."),
        selectInput(ns("adj_year"),"보정 결과 연도",choices=2022:2024,selected=2024),
        d2_panel("성별·나이 보정 전후 LASSO",d2_plot(ns("adjusted"),"510px"),textOutput(ns("demo_coef")),note="비선택 계수는 그림에서 0으로 표시합니다. 보정 전후 각각 λ.min을 사용하므로 변화는 교란뿐 아니라 튜닝 차이도 반영합니다."),
        div(class="d2-grid",d2_panel("연도별 CV 개선율",d2_plot(ns("stability_cv"),"390px"),note="양수는 평균 예측보다 오차가 작음. 음수는 더 큼."),d2_panel("LASSO 선택 안정성",d2_plot(ns("stability_count"),"390px"),note="연도별 후보 식품이 다를 수 있으므로 실제 후보에 존재한 연도 수도 함께 확인합니다.")),
        d2_panel("2개 연도 이상 선택된 식품",d2_table(ns("stable_table"))),
        d2_panel("식품군별 연도 반복 회귀",d2_plot(ns("group_fit"),"730px"),note="모든 식품군과 성별·나이를 함께 포함한 비가중 OLS의 탐색적 95% 신뢰구간. 복합표본·다중비교 보정 없음.")),
      tabPanel("7. 결론",value="conclusion",
        d2_why("WHO 관점에서 무엇을 배울 수 있는가?","예측 정확도 경쟁보다 AI 미달 집단의 특성, 재현되는 신호, 재현되지 않는 결과를 함께 전달합니다."),
        d2_panel("분석 결과의 종합",uiOutput(ns("conclusion"))),
        d2_panel("공중보건 관점의 시사점",p("연령대별 수분 섭취 안내의 우선순위를 검토하고, 식사 특성과 맹물 섭취가 함께 나타나는 집단을 추가 연구 대상으로 고려할 수 있습니다."),p("음료와 맹물의 관계는 대체 효과의 가능성을 탐색할 수 있으나, 음료도 수분 섭취에 기여하며 질환별 수분 제한이 있을 수 있습니다.")),
        d2_panel("한계 및 해석 범위",tags$ul(tags$li("횡단면 자료이므로 인과관계는 판단할 수 없습니다."),tags$li("24RC 하루 기록과 자기보고 맹물은 장기적인 평소 섭취를 완전히 반영하지 않습니다."),tags$li("AI 미달은 실제 부족·탈수 유병률이 아닙니다."),tags$li("고차원 모델은 비가중 탐색 분석이며 CV 튜닝과 평가가 분리되지 않았습니다."),tags$li("희귀 식품, 재료·음식 중복 표현, 복합표본 및 미측정 교란변수에 유의해야 합니다.")),p(class="d2-note","자료: 국민건강영양조사 KNHANES 2022–2024, 65세 이상. KDRIs 기준은 팀 분석 문서의 설정을 사용.")))
    )
  )
}

# A small plotting helper keeps styles consistent and Korean labels browser-rendered.
d2_layout <- function(p,x="",y="",percent=FALSE,legend=TRUE,left=65,bottom=65) {
  p |> layout(font=list(family="system-ui, Noto Sans KR, sans-serif",color=D2_NAVY,size=12),
    paper_bgcolor="#ffffff",plot_bgcolor="#ffffff",showlegend=legend,
    margin=list(l=left,r=22,t=12,b=bottom),
    xaxis=list(title=x,gridcolor="#e8eef0",zerolinecolor="#b9c8ce",automargin=TRUE),
    yaxis=list(title=y,tickformat=if(percent) ".0%" else NULL,gridcolor="#e8eef0",zerolinecolor="#b9c8ce",automargin=TRUE),
    legend=list(orientation="h",x=0,y=-.22),hoverlabel=list(bgcolor="white")) |>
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
      if(is.null(cache)) return(div(class="d2-warning",strong("분석 캐시가 없습니다. "),"README의 순서로 캐시를 생성한 뒤 앱을 다시 실행하세요."))
      if(!isTRUE(cache$water_reviewed)) return(div(class="d2-warning","검토용: 원자료 물 코드와 NF_WATER의 맹물 중복 여부가 확인되지 않았습니다. 배포 전 prepare_data2.R의 검토 설정을 확인하세요."))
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
    output$conclusion <- renderUI({i<-insights();tagList(p(strong("01 · 인구학적 특성"),br(),i$a),p(strong("02 · 식이 정보의 설명력"),br(),i$b," ",i$c),p(strong("03 · 반복되는 식품군 신호"),br(),i$d))})
    output$dimensions <- renderPlotly({d<-available()$dims;plot_ly(d,x=~factor(year),y=~n,type="bar",name="n · 개인",marker=list(color=D2_BLUE)) |> add_bars(y=~p,name="p · 재료+음식",marker=list(color=D2_TEAL)) |> d2_layout("연도","개수") |> layout(barmode="group")})
    output$dim_table <- renderTable({available()$dims |> transmute(연도=year,개인=n,재료=ingredients,음식=dishes,p=p,`p/n`=round(p/n,2),`0 비율`=d2_pct(sparsity),`p > n`=ifelse(p_gt_n,"Yes","No"))},striped=TRUE,spacing="xs")
    period_data <- reactive({available()$eda[[input$age_band]] |> filter(period==input$period) |> mutate(age_band=factor(age_band,levels=if(input$age_band=="age5") D2_AGE else c("65–74","75+")))})
    output$water_hist <- renderPlotly({d<-available()$eda$water_hist |> filter(period==input$period);m<-available()$eda$stats |> filter(period==input$period) |> pull(median_cup);shiny::validate(shiny::need(nrow(d)>0,"표시할 자료 없음"));plot_ly(d,x=~bin,y=~n,type="bar",marker=list(color=D2_BLUE),hovertemplate="%{x} 컵<br>n=%{y}<extra></extra>") |> d2_layout("맹물 (컵/day)","표본 수",legend=FALSE) |> layout(shapes=list(list(type="line",x0=m,x1=m,y0=0,y1=1,yref="paper",line=list(color=D2_ORANGE,dash="dash"))))})
    output$total_hist <- renderPlotly({
      d<-available()$eda$total_hist |> filter(period==input$period)
      plot_ly(d,x=~bin,y=~n,color=~sex_lab,colors=c(D2_BLUE,D2_TEAL),type="bar",opacity=.58) |>
        d2_layout("총수분 (mL/day)","표본 수") |>
        layout(barmode="overlay",shapes=list(
          list(type="line",x0=2100,x1=2100,y0=0,y1=1,yref="paper",line=list(color=D2_BLUE,dash="dash",width=2)),
          list(type="line",x0=1800,x1=1800,y0=0,y1=1,yref="paper",line=list(color=D2_TEAL,dash="dash",width=2))),
          annotations=list(list(x=2100,y=1,xref="x",yref="paper",text="남 AI 2100",showarrow=FALSE,yshift=8,font=list(color=D2_BLUE,size=10)),
                           list(x=1800,y=.90,xref="x",yref="paper",text="여 AI 1800",showarrow=FALSE,font=list(color=D2_TEAL,size=10))),
          margin=list(t=28))
    })
    age_bar <- function(metric,ylabel,pct=FALSE) {
      d<-period_data();d$value<-d[[metric]]
      plot_ly(d,x=~age_band,y=~value,color=~sex_lab,colors=c(D2_BLUE,D2_TEAL),type="bar",text=~paste0("n=",n),hoverinfo="x+y+text+name") |> d2_layout("연령대",ylabel,percent=pct) |> layout(barmode="group",yaxis=list(rangemode="tozero",range=if(pct)c(0,1)else NULL,tickformat=if(pct)".0%"else NULL))
    }
    output$low_age <- renderPlotly(age_bar("low_rate","AI 미달 비율",TRUE))
    output$mean_age <- renderPlotly(age_bar("mean_total","총수분 (mL/day)"))
    output$trend <- renderPlotly({d<-available()$eda$trend;plot_ly(d,x=~factor(year),y=~low_rate,color=~sex_lab,colors=c(D2_BLUE,D2_TEAL),type="scatter",mode="lines+markers") |> d2_layout("연도","AI 미달 비율",percent=TRUE) |> layout(yaxis=list(range=c(0,1),tickformat=".0%"))})
    output$age_table <- renderTable({period_data() |> transmute(성별=sex_lab,연령대=age_band,표본=n,`평균 총수분(mL)`=round(mean_total),`AI 미달`=d2_pct(low_rate))},striped=TRUE,spacing="xs")
    output$scree <- renderPlotly({d<-ann(input$analysis_year)$scree;plot_ly(d,x=~pc,y=~variance,type="scatter",mode="lines+markers",name="개별 PC",line=list(color=D2_TEAL)) |> add_trace(y=~cumulative,name="누적 설명률",line=list(color=D2_BLUE,dash="dot")) |> d2_layout("PC","설명 분산 비율",percent=TRUE)})
    output$loading <- renderPlotly({d<-ann(input$analysis_year)$loading |> filter(pc==input$pc) |> slice_max(abs(loading),n=input$load_n,with_ties=FALSE) |> arrange(loading);d$name<-make.unique(d$name);plot_ly(d,x=~loading,y=~factor(name,levels=name),type="bar",orientation="h",marker=list(color=ifelse(d$loading<0,D2_ORANGE,D2_TEAL))) |> d2_layout("Loading","",legend=FALSE,left=145)})
    output$score <- renderPlotly({d<-ann(input$analysis_year)$score_bins; if(!nrow(d)) return(d2_empty("표시 기준을 충족한 셀 없음"));d$value<-d[[input$score_color]];plot_ly(d,x=~x,y=~y,type="scatter",mode="markers",size=~n,sizes=c(5,25),color=~value,colors=c("#16455C","#36A6A0","#F4D36B"),text=~paste0("표본: ",n,"<br>평균 물: ",round(mean_water,2),"컵<br>평균 비영 변수 수: ",round(mean_items,1)),hoverinfo="text",marker=list(opacity=.8)) |> colorbar(title=if(input$score_color=="mean_water")"컵"else"변수 수") |> d2_layout("PC1","PC2",legend=FALSE)})
    output$pc_groups <- renderPlotly({d<-ann(input$analysis_year)$pc_groups;if(!nrow(d))return(d2_empty("그룹 비교 자료 없음"));plot_ly(d,x=~pc,y=~mean_score,color=~group,colors=c(D2_ORANGE,D2_TEAL),type="bar",text=~paste("n=",n),hoverinfo="x+y+text+name") |> d2_layout("PC","평균 표준화 score") |> layout(barmode="group")})
    output$cor <- renderPlotly({d<-head(ann(input$analysis_year)$cor,10);plot_ly(d,x=~pc,y=~water,type="bar",name="맹물",marker=list(color=D2_BLUE)) |> add_bars(y=~items,name="비영 변수 수",marker=list(color=D2_TEAL)) |> d2_layout("PC","Pearson r") |> layout(barmode="group",yaxis=list(range=c(-1,1)))})
    output$item_cor <- renderText(paste0("비영 변수 수와 맹물의 Pearson r = ",round(ann(input$analysis_year)$item_water_cor,3)))
    output$group_heat <- renderPlotly({a<-ann(input$analysis_year);d<-a$group_load |> select(name,pc,loading) |> pivot_wider(names_from=pc,values_from=loading);z<-as.matrix(d[,c("PC1","PC2","PC3")]);labs<-paste0(a$group_var$pc," (",d2_pct(a$group_var$variance),")");plot_ly(x=labs,y=d$name,z=z,type="heatmap",zmid=0,colorscale=list(c(0,"#D46A37"),c(.5,"#FFFFFF"),c(1,"#087E83")),zmin=-max(abs(z)),zmax=max(abs(z)),hovertemplate="%{y}<br>%{x}<br>loading=%{z:.3f}<extra></extra>") |> d2_layout("","",legend=FALSE,left=115)})
    output$pcr <- renderPlotly({d<-ann(input$cv_year)$pcr_path;m<-d$m[which.min(d$mse)];plot_ly(d,x=~m,y=~mse,type="scatter",mode="lines+markers",line=list(color=D2_TEAL)) |> d2_layout("PC 개수","CV MSE (컵²)",legend=FALSE) |> layout(shapes=list(list(type="line",x0=m,x1=m,y0=0,y1=1,yref="paper",line=list(color=D2_ORANGE,dash="dash"))))})
    output$model_cv <- renderPlotly({d<-ann(input$cv_year)$cv;plot_ly(d,x=~factor(model,levels=model),y=~mse,type="bar",marker=list(color=ifelse(d$model%in%c("Null","Demographics"),"#A6BAC4",D2_TEAL))) |> d2_layout("","CV MSE (컵²)",legend=FALSE,bottom=90)})
    output$cv_table <- renderTable({ann(input$cv_year)$cv |> transmute(모델=model,`CV MSE`=round(mse,3),`사용 변수/PC 수`=n_vars,`Null 대비 개선`=d2_pct(improve))},striped=TRUE,spacing="xs")
    output$cv_note <- renderText({d<-ann(input$cv_year)$cv |> filter(!model%in%c("Null","Demographics"));b<-d[which.min(d$mse),];paste0("식이 모델 중 최소 CV MSE: ",b$model," (평균 기준선 대비 ",d2_pct(b$improve),"). 작은 개선율은 제한적인 예측 정보를 뜻하며 개별 식품보다 식이패턴이 더 중요하다는 인과적 근거는 아닙니다.")})
    food_sel <- reactive(ann(input$food_year)$selected |> filter(model==input$model,rule==input$rule) |> arrange(desc(abs(coef))))
    output$selection_note <- renderText({d<-ann(input$food_year)$selection_n |> filter(model==input$model);paste0(input$model," · λ.min: ",d$n[d$rule=="lambda.min"],"개 / λ.1se: ",d$n[d$rule=="lambda.1se"],"개. 선택한 기준의 비영 계수: ",nrow(food_sel()),"개.")})
    output$food_coef <- renderPlotly({d<-head(food_sel(),input$food_n);if(!nrow(d))return(d2_empty("선택된 식품 없음"));d<-arrange(d,coef);d$name<-make.unique(d$name);plot_ly(d,x=~coef,y=~factor(name,levels=name),type="bar",orientation="h",marker=list(color=ifelse(d$coef<0,D2_ORANGE,D2_TEAL))) |> d2_layout("회귀계수 (컵)","",legend=FALSE,left=150)})
    output$lambda <- renderPlotly({d<-ann(input$food_year)$paths |> filter(model==input$model);plot_ly(d,x=~log(lambda),y=~mse,type="scatter",mode="lines+markers",line=list(color=D2_TEAL),error_y=list(type="data",array=d$se,visible=TRUE,color="#ABC4C7",thickness=1)) |> d2_layout("log(λ)","CV MSE",legend=FALSE) |> layout(shapes=lapply(seq_len(2),function(i){v<-log(c(d$lambda_min[1],d$lambda_1se[1])[i]);list(type="line",x0=v,x1=v,y0=0,y1=1,yref="paper",line=list(color=D2_ORANGE,dash=if(i==1)"solid"else"dash"))}))})
    output$food_table <- renderTable({head(food_sel(),input$food_n) |> transmute(코드=var,식품=name,계수=round(coef,4),식품군=ifelse(is.na(fgrp),"—",fgrp))},striped=TRUE,spacing="xs")
    output$adjusted <- renderPlotly({d<-ann(input$adj_year)$adjusted |> mutate(before=coalesce(before,0),after=coalesce(after,0),importance=pmax(abs(before),abs(after))) |> slice_max(importance,n=20,with_ties=FALSE) |> arrange(importance);if(!nrow(d))return(d2_empty("선택된 식품 없음"));d$name<-make.unique(d$name);plot_ly(d,x=~before,y=~factor(name,levels=name),type="bar",orientation="h",name="보정 전",marker=list(color=D2_BLUE)) |> add_bars(x=~after,name="보정 후",marker=list(color=D2_TEAL)) |> d2_layout("회귀계수 (컵)","",left=150) |> layout(barmode="group")})
    output$demo_coef <- renderText({b<-ann(input$adj_year)$demo_coef;paste0("보정 모형: 여성(남성 대비) ",round(b["sex"],3),"컵, 나이 1세 증가당 ",round(b["age"],3),"컵의 관련성.")})
    output$stability_cv <- renderPlotly({d<-available()$cv_all |> filter(model!="Null");plot_ly(d,x=~model,y=~improve,color=~factor(year),colors=c("#96B9C8",D2_BLUE,D2_TEAL),type="bar") |> d2_layout("","평균 대비 개선율",percent=TRUE,bottom=95) |> layout(barmode="group")})
    output$stability_count <- renderPlotly({d<-available()$stability |> count(n_years,name="n") |> complete(n_years=1:3,fill=list(n=0));plot_ly(d,x=~factor(n_years),y=~n,type="bar",marker=list(color=D2_TEAL)) |> d2_layout("선택된 연도 수","식품·음식 수",legend=FALSE)})
    output$stable_table <- renderTable({available()$stability |> filter(n_years>=2) |> transmute(식품=name,선택연도=years,후보연도수=eligible_years,방향일치=ifelse(same_sign,"Yes","No"),평균계수=round(mean_coef,4))},striped=TRUE,spacing="xs")
    output$group_fit <- renderPlotly({d<-available()$group_fit;lev<-d |> group_by(name) |> summarise(m=mean(estimate),.groups="drop") |> arrange(m) |> pull(name);d$name<-factor(d$name,levels=lev);p<-plot_ly();for(i in seq_along(sort(unique(d$year)))) {yr<-sort(unique(d$year))[i];q<-d |> filter(year==yr);p<-add_trace(p,data=q,x=~estimate,y=as.numeric(q$name)+(i-2)*.22,type="scatter",mode="markers",name=as.character(yr),marker=list(color=c("#96B9C8",D2_BLUE,D2_TEAL)[i],size=7),error_x=list(type="data",symmetric=FALSE,array=q$hi-q$estimate,arrayminus=q$estimate-q$lo,visible=TRUE),text=~as.character(name),hoverinfo="text+x+name")};p |> d2_layout("회귀계수 (컵)","",left=115) |> layout(yaxis=list(tickmode="array",tickvals=seq_along(lev),ticktext=lev),shapes=list(list(type="line",x0=0,x1=0,y0=0,y1=1,yref="paper",line=list(color="#8799A2",dash="dash"))))})
  })
}
