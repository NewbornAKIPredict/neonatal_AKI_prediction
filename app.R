
# 简单稳定的计算器应用
library(shiny)

# 定义UI
ui <- fluidPage(
  title = "轻量级计算器",
  tags$head(
    tags$style(HTML("
      body { 
        font-family: Arial, sans-serif; 
        margin: 20px; 
      }
      .well { 
        background-color: #f9f9f9; 
        padding: 15px; 
      }
    "))
  ),
  
  h2("🧮 轻量级计算器", style = "color: #2c3e50;"),
  
  sidebarLayout(
    sidebarPanel(
      width = 4,
      class = "well",
      h4("输入参数", style = "color: #34495e;"),
      numericInput("num1", "第一个数字:", value = 10, min = -1000, max = 1000),
      selectInput("operation", "选择运算:",
                 choices = c("加法 (+)" = "add", 
                            "减法 (-)" = "subtract",
                            "乘法 (×)" = "multiply", 
                            "除法 (÷)" = "divide")),
      numericInput("num2", "第二个数字:", value = 5, min = -1000, max = 1000),
      actionButton("calc", "开始计算", class = "btn-primary"),
      tags$hr(),
      p("提示: 输入数字后点击计算按钮", style = "font-size: 12px; color: #7f8c8d;")
    ),
    
    mainPanel(
      width = 8,
      h4("计算结果", style = "color: #34495e;"),
      verbatimTextOutput("result_output"),
      tags$hr(),
      h4("计算历史", style = "color: #34495e;"),
      tableOutput("history_table"),
      tags$hr(),
      p("这是一个稳定版本的轻量级计算器应用", 
        style = "text-align: center; color: #95a5a6; font-style: italic;")
    )
  )
)

# 定义服务器逻辑
server <- function(input, output, session) {
  
  # 初始化反应值
  values <- reactiveValues(
    history = data.frame(
      运算 = character(),
      表达式 = character(),
      结果 = numeric(),
      时间 = character(),
      stringsAsFactors = FALSE
    )
  )
  
  # 计算逻辑
  observeEvent(input$calc, {
    # 输入验证
    if (is.na(input$num1) || is.na(input$num2)) {
      output$result_output <- renderPrint({
        "❌ 请输入有效的数字"
      })
      return()
    }
    
    # 除法验证
    if (input$operation == "divide" && input$num2 == 0) {
      output$result_output <- renderPrint({
        "❌ 错误：不能除以零"
      })
      return()
    }
    
    # 执行计算
    result <- switch(input$operation,
      "add" = input$num1 + input$num2,
      "subtract" = input$num1 - input$num2,
      "multiply" = input$num1 * input$num2,
      "divide" = input$num1 / input$num2
    )
    
    # 创建表达式显示
    expression <- switch(input$operation,
      "add" = paste(input$num1, "+", input$num2),
      "subtract" = paste(input$num1, "-", input$num2),
      "multiply" = paste(input$num1, "×", input$num2),
      "divide" = paste(input$num1, "÷", input$num2)
    )
    
    operation_name <- switch(input$operation,
      "add" = "加法",
      "subtract" = "减法", 
      "multiply" = "乘法",
      "divide" = "除法"
    )
    
    # 更新结果
    output$result_output <- renderPrint({
      paste("🎯", expression, "=", round(result, 4))
    })
    
    # 更新历史
    new_entry <- data.frame(
      运算 = operation_name,
      表达式 = expression,
      结果 = round(result, 4),
      时间 = format(Sys.time(), "%H:%M:%S"),
      stringsAsFactors = FALSE
    )
    
    values$history <- rbind(new_entry, values$history)
    if (nrow(values$history) > 5) {
      values$history <- values$history[1:5, ]
    }
  })
  
  # 显示历史表格
  output$history_table <- renderTable({
    if (nrow(values$history) == 0) {
      return(data.frame(提示 = "暂无计算历史"))
    }
    values$history
  }, align = "c")
  
  # 初始显示
  output$result_output <- renderPrint({
    "等待计算..."
  })
}

# 运行应用
shinyApp(ui = ui, server = server)

