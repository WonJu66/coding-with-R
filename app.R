library(shiny)
library(httr2)
library(jsonlite)

ui <- fluidPage(
  titlePanel("R with Claude - 토큰 사용량 표시"),
  sidebarLayout(
    sidebarPanel(
      textAreaInput("prompt", "프롬프트 입력", rows = 5,
                    placeholder = "Claude에게 물어볼 내용을 입력하세요..."),
      actionButton("send", "전송", class = "btn-primary"),
      hr(),
      h4("API 설정"),
      passwordInput("api_key", "Anthropic API 키", placeholder = "sk-ant-..."),
      selectInput("model", "모델 선택",
                  choices = c("claude-sonnet-4-6" = "claude-sonnet-4-6",
                              "claude-haiku-4-5-20251001" = "claude-haiku-4-5-20251001"),
                  selected = "claude-haiku-4-5-20251001")
    ),
    mainPanel(
      h4("응답"),
      verbatimTextOutput("response"),
      hr(),
      h4("토큰 사용량"),
      fluidRow(
        column(4, wellPanel(
          h5("입력 토큰"),
          textOutput("input_tokens")
        )),
        column(4, wellPanel(
          h5("출력 토큰"),
          textOutput("output_tokens")
        )),
        column(4, wellPanel(
          h5("총 토큰"),
          textOutput("total_tokens")
        ))
      ),
      hr(),
      h4("누적 사용량"),
      fluidRow(
        column(4, wellPanel(
          h5("누적 입력 토큰"),
          textOutput("cum_input")
        )),
        column(4, wellPanel(
          h5("누적 출력 토큰"),
          textOutput("cum_output")
        )),
        column(4, wellPanel(
          h5("총 누적 토큰"),
          textOutput("cum_total")
        ))
      ),
      hr(),
      h4("요청 이력"),
      tableOutput("history_table")
    )
  )
)

server <- function(input, output, session) {
  usage_history <- reactiveVal(data.frame(
    시간 = character(),
    입력_토큰 = integer(),
    출력_토큰 = integer(),
    합계 = integer(),
    stringsAsFactors = FALSE
  ))

  current_usage <- reactiveVal(list(input = 0, output = 0))

  observeEvent(input$send, {
    req(input$prompt, input$api_key)

    withProgress(message = "Claude에 요청 중...", {
      tryCatch({
        resp <- request("https://api.anthropic.com/v1/messages") |>
          req_headers(
            "x-api-key" = input$api_key,
            "anthropic-version" = "2023-06-01",
            "content-type" = "application/json"
          ) |>
          req_body_json(list(
            model = input$model,
            max_tokens = 1024,
            messages = list(
              list(role = "user", content = input$prompt)
            )
          )) |>
          req_perform()

        result <- resp_body_json(resp)

        response_text <- result$content[[1]]$text
        in_tokens <- result$usage$input_tokens
        out_tokens <- result$usage$output_tokens

        output$response <- renderText(response_text)
        current_usage(list(input = in_tokens, output = out_tokens))

        new_row <- data.frame(
          시간 = format(Sys.time(), "%H:%M:%S"),
          입력_토큰 = in_tokens,
          출력_토큰 = out_tokens,
          합계 = in_tokens + out_tokens,
          stringsAsFactors = FALSE
        )
        usage_history(rbind(usage_history(), new_row))

      }, error = function(e) {
        output$response <- renderText(paste("오류:", conditionMessage(e)))
      })
    })
  })

  output$input_tokens <- renderText({
    u <- current_usage()
    if (u$input == 0) "—" else format(u$input, big.mark = ",")
  })

  output$output_tokens <- renderText({
    u <- current_usage()
    if (u$output == 0) "—" else format(u$output, big.mark = ",")
  })

  output$total_tokens <- renderText({
    u <- current_usage()
    total <- u$input + u$output
    if (total == 0) "—" else format(total, big.mark = ",")
  })

  output$cum_input <- renderText({
    h <- usage_history()
    if (nrow(h) == 0) return("—")
    format(sum(h$입력_토큰), big.mark = ",")
  })

  output$cum_output <- renderText({
    h <- usage_history()
    if (nrow(h) == 0) return("—")
    format(sum(h$출력_토큰), big.mark = ",")
  })

  output$cum_total <- renderText({
    h <- usage_history()
    if (nrow(h) == 0) return("—")
    format(sum(h$합계), big.mark = ",")
  })

  output$history_table <- renderTable({
    h <- usage_history()
    if (nrow(h) == 0) return(NULL)
    h[order(nrow(h):1), ]
  })
}

shinyApp(ui, server)
