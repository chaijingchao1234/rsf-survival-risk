library(shiny)
library(ranger)

# 载入两个结局的随机生存森林
bundle <- readRDS("model.rds")
years <- bundle$years
vars <- lapply(bundle$models, function(model) model$forest$independent.variable.names)
extra <- setdiff(vars$DFS, vars$OS)
fields <- list()
for (v in vars$DFS) {
  fields[[v]] <- selectInput(v, v, c("请选择" = "", bundle$choices[[v]]),
    selected = "", selectize = FALSE, width = "100%")
}

ui <- fluidPage(
  tags$head(
    tags$title("生存风险预测 | RSF"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "stylesheet", href = "style.css")
  ),
  div(class = "wrap",
    div(class = "brand", span(class = "mark", "RSF"), "随机生存森林",
      span(class = "status", "研究演示 · 仅限模拟数据")),
    h1("生存风险预测"),
    p(class = "leadtext", "选择预测结局，按研究数据的原始编码填写。所有必填项选齐后，结果自动更新。"),
    div(class = "layout",
      div(class = "card",
        div(class = "rowtop", h3("患者特征"),
          div(actionButton("example", "填入示例"), actionButton("clear", "清空"))),
        radioButtons("endpoint", NULL, c("总生存期  OS" = "OS", "无病生存期  DFS" = "DFS"),
          selected = "OS", inline = TRUE),
        div(class = "gridfields", unname(fields[vars$OS])),
        conditionalPanel("input.endpoint == 'DFS'",
          div(class = "gridfields", unname(fields[extra]))),
        div(class = "hint", "数字为类别编码。AGE 需输入年龄分组编码，Ki67 需输入分组编码。请仅使用模拟数据，勿提交真实患者信息。")
      ),
      div(class = "card results",
        div(class = "rowtop", h3("预测结果"), textOutput("count", inline = TRUE)),
        radioButtons("year", "关注时点", setNames(years, paste0(years, " 年")),
          selected = 5, inline = TRUE),
        uiOutput("result"),
        tags$details(tags$summary("风险分组与模型说明"),
          p("风险为 1 减去对应时点的预测生存概率。低、中、高组按训练集 588 人在同一结局、同一时点的回代预测风险三等分。具体界值随时点变化。"),
          p("模型仅做过内部验证，验证集 249 人。研究分组未经临床阈值验证。请确认编码与原研究一致。"))
      )
    ),
    div(class = "foot", "仅用于研究与模型演示，不能单独用于诊断、治疗或随访决策。")
  )
)

server <- function(input, output, session) {
  # 示例为人工构造的编码组合
  example <- c(T = 2, AJCC = 2, surg = 1, N = 1, PR = 1, Ki67 = 2, type = 2,
    RTS = 2, HER2 = 1, endo = 1, ER = 1, Grade = 2, HIST = 1, newthe = 0,
    com = 0, them = 1, AGE = 2)
  observeEvent(input$example, {
    for (v in names(example)) updateSelectInput(session, v, selected = example[[v]])
  })
  observeEvent(input$clear, {
    for (v in vars$DFS) updateSelectInput(session, v, selected = "")
  })

  # 仅使用当前模型要求的变量
  values <- reactive({
    names <- vars[[req(input$endpoint)]]
    sapply(names, function(v) if (is.null(input[[v]])) "" else input[[v]])
  })
  output$count <- renderText({
    x <- values()
    sprintf("已填写 %d / %d", sum(nzchar(x)), length(x))
  })
  risk <- reactive({
    end <- input$endpoint
    model <- bundle$models[[end]]
    x <- values()
    req(all(nzchar(x)))
    patient <- as.data.frame(as.list(x), stringsAsFactors = FALSE)
    for (v in names(x)) {
      req(x[[v]] %in% bundle$choices[[v]])
      levels <- model$forest$covariate.levels[[v]]
      if (length(levels)) {
        patient[[v]] <- factor(x[[v]], levels = levels)
      } else {
        patient[[v]] <- as.numeric(x[[v]])
      }
    }
    pred <- predict(model, data = patient, num.threads = 1)
    pos <- findInterval(years * 12, pred$unique.death.times)
    1 - c(1, pred$survival)[pos + 1]
  })

  output$result <- renderUI({
    x <- values()
    if (!all(nzchar(x))) {
      return(div(class = "empty", h4("等待填写患者特征"),
        p(sprintf("还需选择 %d 项，可点击「填入示例」查看演示。", sum(!nzchar(x))))))
    }
    end <- input$endpoint
    title <- if (end == "OS") "死亡风险" else "DFS 事件风险"
    j <- match(as.numeric(req(input$year)), years)
    r <- risk()
    cuts <- bundle$cuts[[end]]
    groups <- c("低风险", "中风险", "高风险")[1 + (r > cuts[1, ]) + (r > cuts[2, ])]
    last <- max(bundle$models[[end]]$unique.death.times)
    rows <- list()
    for (i in seq_along(years)) {
      rows[[i]] <- tags$tr(class = if (i == j) "focus",
        tags$td(paste0(years[i], " 年", if (i == 4) "*" else "")),
        tags$td(sprintf("%.2f%%", 100 * r[i])),
        tags$td(sprintf("%.2f%%", 100 * (1 - r[i]))), tags$td(groups[i]))
    }
    tagList(
      if (all(x == as.character(example[names(x)]))) div(class = "demo", "当前为示例编码"),
      div(class = "hero", paste0(years[j], " 年", title),
        div(class = "number", sprintf("%.2f%%", 100 * r[j]), span(groups[j])),
        sprintf("该时点分组界值为 %.2f%% 和 %.2f%%", 100 * cuts[1, j], 100 * cuts[2, j])),
      tags$table(tags$thead(tags$tr(tags$th("时点"), tags$th("事件风险"),
        tags$th("生存概率"), tags$th("分组"))), tags$tbody(rows)),
      div(class = "hint", sprintf("* 最后事件时间为第 %d 个月，10 年结果沿用该时点的估计，请谨慎解读。", last))
    )
  })
}

shinyApp(ui, server)