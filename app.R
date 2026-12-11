## ============================================================================
## Investor dashboard | Gaurav Singh Bisht (TM2524324) | Financial Analytics
## Domestic-cycle value portfolio, INR 20 lakh, NIFTY 50, 31-Jul to 30-Oct-2026
## Every number is computed inside the app from app_data.rds (prices, books,
## weights, 3-year returns) produced by R_Scripts/E2_checks_and_dashboard_feed.R
## Start: shiny::runApp("R_Shiny_Dashboard") from the project folder
## ============================================================================
suppressPackageStartupMessages({ library(shiny); library(shinydashboard); library(DT); library(plotly) })
home <- if (file.exists("app_data.rds")) "." else "R_Shiny_Dashboard"
A <- readRDS(file.path(home, "app_data.rds"))
S0 <- A$SET; H <- A$hold; secmap <- setNames(A$STOCKS$sector, A$STOCKS$id); namemap <- setNames(A$STOCKS$name, A$STOCKS$id)
TEAL <- "#1B6F6A"; INK <- "#2B2B2B"; PAL <- c("#1B6F6A", "#3C3C3C", "#7A7A7A", "#A9A9A9", "#D0D0D0", "#5E9C97")
rfd <- (1 + S0$rf)^(1 / 252) - 1

r_of <- function(v) v[-1] / v[-length(v)] - 1
P <- function(x, d = 2) ifelse(is.na(x), "-", formatC(100 * x, format = "f", digits = d) |> paste0("%"))
RS <- function(x) paste0("Rs ", formatC(round(x), big.mark = ",", format = "d"))
stats_of <- function(rp, rb) {
  n <- length(rp); a <- (prod(1 + rp))^(252 / n) - 1; ab <- (prod(1 + rb))^(252 / n) - 1; rfa <- (1 + rfd)^252 - 1
  v <- sd(rp) * sqrt(252); vb <- sd(rb) * sqrt(252); fit <- coef(lm(I(rp - rfd) ~ I(rb - rfd)))
  dd <- sqrt(mean(pmin(rp - rfd, 0)^2)) * sqrt(252); te <- sd(rp - rb) * sqrt(252); sh <- (a - rfa) / v
  c(total = prod(1 + rp) - 1, nifty = prod(1 + rb) - 1, excess = prod(1 + rp) - prod(1 + rb), ann = a, vol = v, beta = fit[[2]],
    downside = dd, te = te, sharpe = sh, sortino = (a - rfa) / dd, treynor = (a - rfa) / fit[[2]], ir = (a - ab) / te,
    m2 = rfa + sh * vb, alpha = (1 + fit[[1]])^252 - 1)
}
dd_of <- function(v) v / cummax(v) - 1
tbl <- function(d, pc = NULL, rd = NULL, n = 10) { x <- datatable(d, rownames = FALSE, extensions = "Buttons",
    options = list(dom = "Bfrtip", buttons = list("copy", "csv", "excel"), pageLength = n, scrollX = TRUE))
  if (length(pc)) x <- formatPercentage(x, pc, 2); if (length(rd)) x <- formatRound(x, rd, 2); x }
plt <- function(p, ...) layout(p, font = list(family = "Helvetica", size = 11, color = INK), legend = list(orientation = "h"), ...)
vbox <- function(v, s, ic, col = "teal") valueBox(v, s, icon = icon(ic), color = col)

ui <- dashboardPage(skin = "black",
  dashboardHeader(title = "G. S. Bisht | Value Portfolio", titleWidth = 290),
  dashboardSidebar(width = 290,
    sidebarMenu(id = "menu",
      menuItem("Executive overview", tabName = "ov", icon = icon("gauge")),
      menuItem("Fundamental analysis", tabName = "fa", icon = icon("magnifying-glass-dollar")),
      menuItem("Technical analysis", tabName = "ta", icon = icon("chart-line")),
      menuItem("Portfolio holdings", tabName = "ho", icon = icon("briefcase")),
      menuItem("Portfolio optimisation", tabName = "op", icon = icon("sliders")),
      menuItem("Portfolio performance", tabName = "pe", icon = icon("arrow-trend-up")),
      menuItem("Risk analytics", tabName = "ri", icon = icon("shield-halved")),
      menuItem("Risk-adjusted performance", tabName = "ra", icon = icon("scale-balanced")),
      menuItem("VaR and expected shortfall", tabName = "va", icon = icon("triangle-exclamation")),
      menuItem("Performance attribution", tabName = "at", icon = icon("layer-group")),
      menuItem("Data sources and checks", tabName = "ds", icon = icon("database"))),
    hr(),
    selectInput("alloc", "Allocation method", rownames(A$W), A$final),
    dateRangeInput("rng", "Dates", S0$decision_day, S0$perf_to, S0$decision_day, S0$perf_to, format = "dd M yyyy"),
    checkboxGroupInput("stk", "Stocks", H, H),
    checkboxGroupInput("sec", "Sectors", unique(secmap[H]), unique(secmap[H])),
    div(style = "padding:0 15px;font-size:11px;color:#bbb", "Historical simulation (backtest). Decisions dated 31-Jul-2026. Not investment advice.")),
  dashboardBody(tags$head(tags$style(HTML(".content-wrapper{background:#EEF1F1}.box{border-top-color:#1B6F6A}
      .box-title{font-weight:bold}.small-box h3{font-size:24px}.small-box p{font-size:13px}"))),
    tabItems(
      tabItem("ov", fluidRow(valueBoxOutput("b1", 3), valueBoxOutput("b2", 3), valueBoxOutput("b3", 3), valueBoxOutput("b4", 3)),
        fluidRow(box(width = 8, title = "Rs 20 lakh: portfolio vs NIFTY 50", plotlyOutput("g_growth", height = 320)),
                 box(width = 4, title = "Mandate and set-up", tableOutput("mand"))),
        fluidRow(box(width = 12, title = "What drove performance - investor note", htmlOutput("note")))),
      tabItem("fa", fluidRow(box(width = 5, title = "Top-down sector view", plotlyOutput("g_sec", height = 300)),
                             box(width = 7, title = "Price relative to residual-income value (1 = fair)", plotlyOutput("g_pv", height = 300))),
        fluidRow(box(width = 12, title = "Nine-factor scorecard", DTOutput("t_card"))),
        fluidRow(box(width = 12, title = "Ratios, residual-income valuation and margin of safety", DTOutput("t_val")))),
      tabItem("ta", fluidRow(box(width = 3, selectInput("tk", "Stock", H), checkboxGroupInput("ov", "Show",
          c("SMA50","SMA200","EMA50","Bollinger"), c("SMA50","SMA200","Bollinger")),
          helpText("Tranche A: 50% at 3-Aug open. Tranche B: 50% at the next open after RSI(14) <= 40 or a close at/below the lower Bollinger band (3-Aug to 30-Sep); otherwise 1-Oct.")),
        box(width = 9, plotlyOutput("g_ta", height = 560))),
        fluidRow(box(width = 12, title = "Entry tranches", DTOutput("t_tr"))), fluidRow(box(width = 12, title = "Indicators at the 31-Jul-2026 close", DTOutput("t_snap")))),
      tabItem("ho", fluidRow(box(width = 8, title = "Positions on 30-Oct-2026 (final allocation)", DTOutput("t_pos")),
                             box(width = 4, title = "Sector weights - selected allocation", plotlyOutput("g_pie", height = 300))),
        fluidRow(box(width = 12, title = "Why each stock is held", DTOutput("t_why")))),
      tabItem("op", fluidRow(box(width = 6, title = "Weights by method", plotlyOutput("g_w", height = 300)),
                             box(width = 6, title = "Efficient frontier", plotlyOutput("g_fr", height = 300))),
        fluidRow(box(width = 6, title = "Ex-ante comparison", DTOutput("t_sum")), box(width = 6, title = "Risk share of selected method", plotlyOutput("g_rs", height = 280))),
        fluidRow(box(width = 6, title = "Weekly correlation (3 years)", plotlyOutput("g_cor", height = 300)), box(width = 6, title = "Weight stability (estimation risk)", DTOutput("t_st")))),
      tabItem("pe", fluidRow(box(width = 12, title = "Cumulative total return: portfolio, stocks and NIFTY 50", plotlyOutput("g_cum", height = 330))),
        fluidRow(box(width = 6, title = "Monthly returns", plotlyOutput("g_mo", height = 280)), box(width = 6, title = "Cumulative excess return", plotlyOutput("g_ex", height = 280))),
        fluidRow(box(width = 6, title = "Monthly table", DTOutput("t_mo")), box(width = 6, title = "Daily returns", DTOutput("t_d")))),
      tabItem("ri", fluidRow(valueBoxOutput("c1", 3), valueBoxOutput("c2", 3), valueBoxOutput("c3", 3), valueBoxOutput("c4", 3)),
        fluidRow(box(width = 6, title = "Drawdown", plotlyOutput("g_dd", height = 300)),
                 box(width = 6, title = "Rolling volatility", sliderInput("win", "Window", 10, 40, 20, 5), plotlyOutput("g_rv", height = 230))),
        fluidRow(box(width = 12, title = "Stock risk over the selected dates", DTOutput("t_sr")))),
      tabItem("ra", fluidRow(box(width = 12, title = "Risk-adjusted measures (selected dates, annualised)", DTOutput("t_ra"))),
        fluidRow(box(width = 7, title = "Ratios by allocation", plotlyOutput("g_ra", height = 300)), box(width = 5, title = "How to read them", tableOutput("t_how")))),
      tabItem("va", fluidRow(box(width = 3, sliderInput("cf", "Confidence", 0.90, 0.995, 0.95, 0.005),
          radioButtons("mt", "Method", c("Historical", "Parametric normal", "Monte Carlo")), sliderInput("hd", "Horizon (days)", 1, 20, 1),
          helpText("Sample: 739 daily returns before formation (31-Jul-2023 to 31-Jul-2026) with the selected weights. Monte Carlo: 10,000 multivariate-normal draws.")),
        box(width = 9, fluidRow(valueBoxOutput("vv1", 4), valueBoxOutput("vv2", 4), valueBoxOutput("vv3", 4)), plotlyOutput("g_var", height = 300))),
        fluidRow(box(width = 12, title = "Out-of-sample check: evaluation days with losses beyond the 1-day VaR", DTOutput("t_bt")))),
      tabItem("at", fluidRow(box(width = 6, title = "Contribution over the selected dates", plotlyOutput("g_ct", height = 300)),
                             box(width = 6, title = "Brinson-Fachler (price basis, full window)", plotlyOutput("g_bf", height = 300))),
        fluidRow(box(width = 7, title = "Attribution table", DTOutput("t_bf")), box(width = 5, title = "Bridge to the actual result", DTOutput("t_rec")))),
      tabItem("ds", fluidRow(box(width = 12, title = "Sources (with access date)", DTOutput("t_src"))),
        fluidRow(box(width = 6, title = "Macro inputs", DTOutput("t_mac")), box(width = 6, title = "Validation checks", DTOutput("t_chk"))))
    )))

server <- function(input, output, session) {
  win <- reactive({ d <- input$rng; if (any(is.na(d)) || d[2] <= d[1]) c(S0$decision_day, S0$perf_to) else d })
  bk <- reactive(A$books[[input$alloc]])
  cut_ <- reactive({ nv <- bk()$nav; k <- nv$date >= win()[1] & nv$date <= win()[2]; list(nv = nv[k, ], b = A$nifty[k, ]) })
  st <- reactive({ z <- cut_(); stats_of(r_of(z$nv$nav), r_of(z$b$nav)) })
  sel <- reactive({ s <- intersect(input$stk, H); s[secmap[s] %in% input$sec] })

  output$b1 <- renderValueBox(vbox(RS(tail(cut_()$nv$nav, 1)), "Portfolio value", "indian-rupee-sign"))
  output$b2 <- renderValueBox(vbox(P(st()["total"]), paste("Return -", input$alloc), "percent"))
  output$b3 <- renderValueBox(vbox(P(st()["nifty"]), "NIFTY 50 (price)", "landmark", "black"))
  output$b4 <- renderValueBox(vbox(P(st()["excess"]), "Excess vs NIFTY 50", "arrows-up-down", if (st()["excess"] >= 0) "teal" else "maroon"))
  output$g_growth <- renderPlotly({ z <- cut_()
    plot_ly(x = z$nv$date, y = z$nv$nav / 1e5, type = "scatter", mode = "lines", name = "Portfolio", line = list(color = TEAL, width = 2.5)) |>
      add_trace(x = z$b$date, y = z$b$nav / 1e5, mode = "lines", name = "NIFTY 50", line = list(color = INK, dash = "dot")) |> plt(yaxis = list(title = "Rs lakh")) })
  output$mand <- renderTable(data.frame(Field = c("Capital", "Style", "Horizon", "Risk", "Benchmark", "Decision", "Window", "Rules", "Final method"),
    Setting = c("Rs 20,00,000", S0$style, S0$horizon, S0$risk, S0$benchmark, "31-Jul-2026 close", "3-Aug to 30-Oct-2026 (62 sessions)",
                "Long only, no leverage, 10%-30% per stock", A$final)), spacing = "xs", striped = TRUE)
  output$note <- renderUI({ s <- st(); c0 <- A$ct[A$ct$id != "CASH", ]
    HTML(sprintf("<p>Between %s and %s the <b>%s</b> book returned <b>%s</b> (total return) against <b>%s</b> for the NIFTY 50 price index (excess <b>%s</b>). Beta was %.2f and annualised volatility %s.</p>
      <p>Over the full window, <b>%s</b> was the best contributor and <b>%s</b> the weakest: autos and oil &amp; gas were hit hardest as crude stayed near USD 90 and the September sell-off hit cyclicals. The domestic-cycle tilt (power, construction, autos) hurt relative performance, while IT, which this strategy avoided, rallied in October.</p>
      <p><b>Risks:</b> an oil shock, a rate hike if inflation moves towards 5-6%%, and execution risk at L&amp;T. All five holdings traded above their residual-income values at formation, so the value case rests on relative multiples. <b>Limitation:</b> 62 days is too short to judge a three-year strategy.</p>",
      format(win()[1], "%d %b %Y"), format(win()[2], "%d %b %Y"), input$alloc, P(s["total"]), P(s["nifty"]), P(s["excess"]), s["beta"], P(s["vol"]),
      namemap[c0$id[which.max(c0$contribution)]], namemap[c0$id[which.min(c0$contribution)]])) })

  output$g_sec <- renderPlotly(plot_ly(A$sectors, y = ~reorder(sector, score), x = ~score, type = "bar", orientation = "h",
    marker = list(color = ifelse(A$sectors$status == "Shortlisted", TEAL, "#C8C8C8")), text = ~sprintf("%.2f", score), textposition = "outside") |>
      plt(xaxis = list(range = c(0, 4.8), title = "score"), yaxis = list(title = "")))
  output$g_pv <- renderPlotly({ v <- A$val; v$pv <- v$price / v$iv_base; v <- v[order(v$pv), ]
    plot_ly(v, x = ~pv, y = ~factor(id, levels = id), type = "bar", orientation = "h", marker = list(color = ifelse(v$id %in% H, TEAL, "#C8C8C8"))) |>
      plt(xaxis = list(title = "price / intrinsic value"), yaxis = list(title = ""),
          shapes = list(list(type = "line", x0 = 1, x1 = 1, y0 = 0, y1 = 1, yref = "paper", line = list(dash = "dash")))) })
  output$t_card <- renderDT(tbl(A$card[, c("id","sector", names(S0$weights), "composite","value_subscore","sector_status")], rd = c("composite","value_subscore"), n = 17))
  output$t_val <- renderDT({ v <- merge(A$ratios[, c("id","pe","pb","roe_avg_3y","eps_cagr_3y","dividend_yield")], A$val[, c("id","ke","iv_bear","iv_base","iv_bull","graham_number","mos_base","verdict")], by = "id")
    v$held <- v$id %in% H; tbl(v, pc = c("roe_avg_3y","eps_cagr_3y","dividend_yield","ke","mos_base"), rd = c("pe","pb","iv_bear","iv_base","iv_bull","graham_number"), n = 17) })

  output$g_ta <- renderPlotly({ k <- input$tk; d <- A$tech[[k]]; d <- d[d$date >= as.Date("2026-01-01"), ]; e <- A$tranches[A$tranches$id == k, ]
    p <- plot_ly(d, x = ~date, type = "ohlc", open = ~Open, high = ~High, low = ~Low, close = ~Close, name = k,
                 increasing = list(line = list(color = INK)), decreasing = list(line = list(color = "#9A9A9A")))
    cols <- c(SMA50 = TEAL, SMA200 = INK, EMA50 = "#8C8C8C")
    for (o in intersect(input$ov, names(cols))) p <- add_trace(p, x = d$date, y = d[[o]], type = "scatter", mode = "lines", name = o, line = list(color = cols[[o]]), inherit = FALSE)
    if ("Bollinger" %in% input$ov) for (b in c("BB_Upper","BB_Lower")) p <- add_trace(p, x = d$date, y = d[[b]], type = "scatter", mode = "lines", name = b, line = list(color = "#BDBDBD", dash = "dot"), inherit = FALSE)
    p <- add_trace(p, x = as.Date(e$entry_day), y = e$entry_open, type = "scatter", mode = "markers+text", text = paste("Tranche", e$tranche), textposition = "top center",
                   name = "Buys", marker = list(size = 12, color = "#B22222", symbol = "triangle-up"), inherit = FALSE)
    q2 <- plot_ly(d, x = ~date, y = ~RSI14, type = "scatter", mode = "lines", name = "RSI", line = list(color = TEAL))
    q3 <- plot_ly(d, x = ~date, y = ~MACD_Hist, type = "bar", name = "MACD hist", marker = list(color = "#C8C8C8")) |>
      add_trace(x = d$date, y = d$MACD, type = "scatter", mode = "lines", name = "MACD", line = list(color = INK), inherit = FALSE) |>
      add_trace(x = d$date, y = d$MACD_Signal, type = "scatter", mode = "lines", name = "Signal", line = list(color = TEAL, dash = "dash"), inherit = FALSE)
    q4 <- plot_ly(d, x = ~date, y = ~Volume, type = "bar", name = "Volume", marker = list(color = "#A9A9A9"))
    subplot(p, q2, q3, q4, nrows = 4, shareX = TRUE, heights = c(.52, .16, .16, .16)) |> plt(xaxis = list(rangeslider = list(visible = FALSE))) })
  output$t_tr <- renderDT(tbl(A$tranches[A$tranches$id %in% sel(), ], rd = c("entry_open","rsi_at_trigger")))
  output$t_snap <- renderDT(tbl(A$snapshot[A$snapshot$id %in% sel(), ], pc = c("atr_pct","vs_sma200"),
    rd = c("close","sma20","sma50","sma200","ema50","rsi14","macd","macd_signal","pct_b","bb_lower","bb_upper","atr14","volume_ratio","support60","resistance60")))

  output$t_pos <- renderDT(tbl(A$pos[A$pos$id %in% sel(), c("id","sector","shares","avg_cost","invested","first_buy","second_buy","value_30oct","target_weight","weight_30oct","pnl","return_on_cost")],
    pc = c("target_weight","weight_30oct","return_on_cost"), rd = c("avg_cost","invested","value_30oct","pnl")))
  output$g_pie <- renderPlotly(plot_ly(labels = secmap[H], values = A$W[input$alloc, H], type = "pie", hole = 0.5, marker = list(colors = PAL)) |> plt())
  output$t_why <- renderDT({ w <- merge(A$card[A$card$id %in% H, c("id","sector","composite","value_subscore")], A$val[, c("id","iv_base","mos_base","verdict")], by = "id")
    w$tranche_B <- A$tranches$basis[A$tranches$tranche == "B"][match(w$id, A$tranches$id[A$tranches$tranche == "B"])]
    w$weight <- A$W[input$alloc, w$id]; tbl(w[w$id %in% sel(), ], pc = c("mos_base","weight"), rd = c("composite","value_subscore","iv_base")) })

  output$g_w <- renderPlotly({ p <- plot_ly(); for (i in 1:nrow(A$W)) p <- add_trace(p, x = colnames(A$W), y = A$W[i, ], type = "bar", name = rownames(A$W)[i], marker = list(color = PAL[i]))
    p |> plt(barmode = "group", yaxis = list(tickformat = ".0%")) })
  output$g_fr <- renderPlotly({ p <- plot_ly()
    for (s in unique(A$fr$set)) { f <- A$fr[A$fr$set == s, ]; p <- add_trace(p, x = f$Vol, y = f$Return, type = "scatter", mode = "lines", name = s, line = list(color = if (grepl("bounds", s)) TEAL else "#9A9A9A")) }
    p |> add_trace(x = A$summ$volatility, y = A$summ$exp_return, type = "scatter", mode = "markers", text = A$summ$allocation, name = "Methods", marker = list(size = 11, color = "#B22222")) |>
      add_trace(x = sqrt(diag(A$S)), y = A$mu, type = "scatter", mode = "markers+text", text = names(A$mu), textposition = "top center", name = "Stocks", marker = list(color = INK)) |>
      plt(xaxis = list(title = "volatility", tickformat = ".0%"), yaxis = list(title = "expected return", tickformat = ".0%")) })
  output$t_sum <- renderDT(tbl(A$summ[, c("allocation","exp_return","volatility","sharpe","beta","effective_n","top_risk_share","passes_concentration_guard","final")],
                               pc = c("exp_return","volatility","top_risk_share"), rd = c("sharpe","beta","effective_n")))
  output$g_rs <- renderPlotly({ w <- A$W[input$alloc, ]; v <- drop(w %*% A$S %*% w); rs <- w * drop(A$S %*% w) / v
    plot_ly(x = names(w), y = w, type = "bar", name = "Weight", marker = list(color = "#C8C8C8")) |> add_trace(y = rs, type = "bar", name = "Risk share", marker = list(color = TEAL)) |>
      plt(barmode = "group", yaxis = list(tickformat = ".0%")) })
  output$g_cor <- renderPlotly(plot_ly(x = H, y = H, z = A$Cr, type = "heatmap", colorscale = list(c(0, "white"), c(1, TEAL)), zmin = 0, zmax = 1, text = round(A$Cr, 2), texttemplate = "%{text}"))
  output$t_st <- renderDT(tbl(A$st, rd = H))

  output$g_cum <- renderPlotly({ z <- cut_(); ad <- A$adj[A$adj$date >= win()[1] & A$adj$date <= win()[2], ]
    p <- plot_ly(x = z$nv$date, y = z$nv$nav / z$nv$nav[1] - 1, type = "scatter", mode = "lines", name = "Portfolio", line = list(color = TEAL, width = 3)) |>
      add_trace(x = z$b$date, y = z$b$nav / z$b$nav[1] - 1, mode = "lines", name = "NIFTY 50", line = list(color = INK, dash = "dash"))
    for (i in seq_along(sel())) { k <- sel()[i]; p <- add_trace(p, x = ad$date, y = ad[[k]] / ad[[k]][1] - 1, mode = "lines", name = k, line = list(width = 1, color = PAL[(i %% 5) + 2])) }
    p |> plt(yaxis = list(tickformat = ".1%")) })
  mon <- reactive({ nv <- bk()$nav; e <- tapply(seq_len(nrow(nv)), format(nv$date, "%Y-%m"), max); i <- c(1, e)
    data.frame(month = format(nv$date[e], "%b-%Y"), portfolio = r_of(nv$nav[i]), nifty50 = r_of(A$nifty$nav[i]))[-1, ] |> transform(excess = portfolio - nifty50) })
  output$g_mo <- renderPlotly({ m <- mon(); plot_ly(m, x = ~month, y = ~portfolio, type = "bar", name = "Portfolio", marker = list(color = TEAL)) |>
      add_trace(y = ~nifty50, name = "NIFTY 50", marker = list(color = "#A9A9A9")) |> plt(barmode = "group", yaxis = list(tickformat = ".1%"), xaxis = list(categoryorder = "array", categoryarray = m$month)) })
  output$t_mo <- renderDT(tbl(mon(), pc = c("portfolio","nifty50","excess")))
  output$g_ex <- renderPlotly({ z <- cut_(); plot_ly(x = z$nv$date, y = z$nv$nav / z$nv$nav[1] - z$b$nav / z$b$nav[1], type = "scatter", mode = "lines", fill = "tozeroy",
      line = list(color = TEAL), fillcolor = "rgba(27,111,106,0.2)") |> plt(yaxis = list(tickformat = ".1%", title = "portfolio minus NIFTY")) })
  output$t_d <- renderDT({ z <- cut_(); tbl(data.frame(date = z$nv$date[-1], portfolio = r_of(z$nv$nav), nifty50 = r_of(z$b$nav)), pc = c("portfolio","nifty50")) })

  output$c1 <- renderValueBox(vbox(P(st()["vol"]), "Volatility (ann.)", "wave-square"))
  output$c2 <- renderValueBox(vbox(sprintf("%.2f", st()["beta"]), "Beta vs NIFTY 50", "b"))
  output$c3 <- renderValueBox(vbox(P(min(dd_of(cut_()$nv$nav))), "Maximum drawdown", "arrow-down", "maroon"))
  output$c4 <- renderValueBox(vbox(P(st()["downside"]), "Downside deviation", "arrow-down-wide-short", "black"))
  output$g_dd <- renderPlotly({ z <- cut_(); plot_ly(x = z$nv$date, y = dd_of(z$nv$nav), type = "scatter", mode = "lines", name = "Portfolio", fill = "tozeroy",
      line = list(color = TEAL), fillcolor = "rgba(27,111,106,0.2)") |> add_trace(x = z$b$date, y = dd_of(z$b$nav), mode = "lines", fill = "none", name = "NIFTY 50", line = list(color = INK, dash = "dot")) |>
      plt(yaxis = list(tickformat = ".1%")) })
  output$g_rv <- renderPlotly({ z <- cut_(); a <- r_of(z$nv$nav); b <- r_of(z$b$nav); k <- input$win
    if (length(a) <= k) return(plot_ly() |> plt(title = "choose a longer period"))
    f <- function(r) sapply(k:length(r), function(i) sd(r[(i - k + 1):i]) * sqrt(252))
    plot_ly(x = z$nv$date[-1][k:length(a)], y = f(a), type = "scatter", mode = "lines", name = "Portfolio", line = list(color = TEAL)) |>
      add_trace(y = f(b), mode = "lines", name = "NIFTY 50", line = list(color = INK, dash = "dot")) |> plt(yaxis = list(tickformat = ".0%")) })
  output$t_sr <- renderDT({ ad <- A$adj[A$adj$date >= win()[1] & A$adj$date <= win()[2], ]; b <- r_of(ad$NIFTY50)
    tbl(data.frame(id = sel(), total_return = sapply(sel(), function(k) tail(ad[[k]], 1) / ad[[k]][1] - 1), volatility = sapply(sel(), function(k) sd(r_of(ad[[k]])) * sqrt(252)),
                   beta = sapply(sel(), function(k) cov(r_of(ad[[k]]), b) / var(b)), max_drawdown = sapply(sel(), function(k) min(dd_of(ad[[k]]))), row.names = NULL),
        pc = c("total_return","volatility","max_drawdown"), rd = "beta") })

  ra <- reactive({ k <- A$nifty$date >= win()[1] & A$nifty$date <= win()[2]; b <- r_of(A$nifty$nav[k])
    out <- do.call(rbind, lapply(names(A$books), function(a) { s <- stats_of(r_of(A$books[[a]]$nav$nav[k]), b)
      data.frame(allocation = a, total = s[["total"]], excess = s[["excess"]], vol = s[["vol"]], beta = s[["beta"]], sharpe = s[["sharpe"]], sortino = s[["sortino"]],
                 treynor = s[["treynor"]], info_ratio = s[["ir"]], m2 = s[["m2"]], jensen_alpha = s[["alpha"]]) }))
    s <- stats_of(b, b)
    rbind(out, data.frame(allocation = "NIFTY 50", total = s[["total"]], excess = 0, vol = s[["vol"]], beta = 1, sharpe = s[["sharpe"]], sortino = s[["sortino"]],
                          treynor = s[["treynor"]], info_ratio = NA, m2 = s[["ann"]], jensen_alpha = 0)) })
  output$t_ra <- renderDT(tbl(ra(), pc = c("total","excess","vol","m2","jensen_alpha"), rd = c("beta","sharpe","sortino","treynor","info_ratio")))
  output$g_ra <- renderPlotly(plot_ly(ra(), x = ~allocation, y = ~sharpe, type = "bar", name = "Sharpe", marker = list(color = TEAL)) |>
      add_trace(y = ~sortino, name = "Sortino", marker = list(color = INK)) |> add_trace(y = ~info_ratio, name = "Information ratio", marker = list(color = "#BDBDBD")) |> plt(barmode = "group"))
  output$t_how <- renderTable(data.frame(Measure = c("Sharpe", "Sortino", "Treynor", "Information ratio", "M-squared", "Jensen's alpha"),
    Meaning = c("excess return per unit of total risk", "excess return per unit of downside risk (MAR = T-bill)", "excess return per unit of beta",
                "excess over NIFTY per unit of tracking error", "return at NIFTY's volatility (% p.a.)", "CAPM regression intercept (% p.a.)")), spacing = "xs")

  pr <- reactive({ w <- A$W[input$alloc, H]; drop(as.matrix(A$daily3y[, H]) %*% w) })
  tail_ <- reactive({ r <- pr(); a <- 1 - input$cf
    if (input$mt == "Historical") { q <- quantile(r, a); es <- mean(r[r <= q]) }
    else if (input$mt == "Parametric normal") { q <- mean(r) + qnorm(a) * sd(r); es <- mean(r) - sd(r) * dnorm(qnorm(a)) / a }
    else { set.seed(S0$seed); R <- as.matrix(A$daily3y[, H]); Z <- matrix(rnorm(10000 * length(H)), 10000) %*% chol(cov(R))
      sim <- drop(sweep(Z, 2, colMeans(R), "+") %*% A$W[input$alloc, H]); q <- quantile(sim, a); es <- mean(sim[sim <= q]) }
    c(var = -unname(q) * sqrt(input$hd), es = -unname(es) * sqrt(input$hd), q = unname(q), e = unname(es)) })
  output$vv1 <- renderValueBox(vbox(P(tail_()["var"]), sprintf("VaR %.1f%%, %d day(s): %s", 100 * input$cf, input$hd, RS(tail_()["var"] * S0$capital)), "triangle-exclamation", "maroon"))
  output$vv2 <- renderValueBox(vbox(P(tail_()["es"]), paste("Expected shortfall:", RS(tail_()["es"] * S0$capital)), "skull-crossbones", "black"))
  output$vv3 <- renderValueBox(vbox(length(pr()), "daily observations", "list-ol"))
  output$g_var <- renderPlotly(plot_ly(x = pr(), type = "histogram", nbinsx = 70, marker = list(color = "#B5B5B5"), name = "daily return") |>
      plt(xaxis = list(tickformat = ".1%"), shapes = list(list(type = "line", x0 = tail_()["q"], x1 = tail_()["q"], y0 = 0, y1 = 1, yref = "paper", line = list(color = TEAL, width = 2)),
                                                         list(type = "line", x0 = tail_()["e"], x1 = tail_()["e"], y0 = 0, y1 = 1, yref = "paper", line = list(color = "#B22222", dash = "dash")))))
  output$t_bt <- renderDT({ ev <- r_of(bk()$nav$nav); r <- pr()
    tbl(do.call(rbind, lapply(c(0.95, 0.99), function(cf) { v <- -quantile(r, 1 - cf)[[1]]
      data.frame(confidence = cf, hist_var_1d = v, days = length(ev), exceptions = sum(ev < -v), expected = round(length(ev) * (1 - cf), 2)) })), pc = "hist_var_1d") })

  ctr <- reactive({ nv <- bk()$nav; k <- nv$date >= win()[1] & nv$date <= win()[2]; z <- nv[k, ]; tr <- bk()$trades; v0 <- z$nav[1]
    s <- sapply(H, function(h) (tail(z[[h]], 1) - z[[h]][1] - sum(tr$paid[tr$id == h & tr$date > z$date[1] & tr$date <= tail(z$date, 1)])) / v0)
    data.frame(item = c(H, "CASH"), contribution = c(s, (tail(z$nav, 1) - v0) / v0 - sum(s))) })
  output$g_ct <- renderPlotly({ c0 <- ctr(); c0 <- c0[order(c0$contribution), ]
    plot_ly(c0, x = ~contribution, y = ~factor(item, levels = item), type = "bar", orientation = "h", marker = list(color = ifelse(c0$contribution >= 0, TEAL, "#A9A9A9")),
            text = ~sprintf("%+.2f pp", 100 * contribution), textposition = "auto") |> plt(xaxis = list(tickformat = ".1%"), yaxis = list(title = "")) })
  output$g_bf <- renderPlotly({ e <- A$E[A$E$sector != "TOTAL", ]
    plot_ly(e, y = ~sector, x = ~Allocation, type = "bar", orientation = "h", name = "Allocation", marker = list(color = TEAL)) |>
      add_trace(x = ~Selection, name = "Selection", marker = list(color = INK)) |> add_trace(x = ~Interaction, name = "Interaction", marker = list(color = "#C8C8C8")) |>
      plt(barmode = "group", xaxis = list(tickformat = ".1%"), yaxis = list(title = "")) })
  output$t_bf <- renderDT(tbl(A$E, pc = c("wp","wb","rp","rb","Allocation","Selection","Interaction","Total"), n = 8))
  output$t_rec <- renderDT(tbl(transform(A$rec, value = round(value, 6)), n = 11))
  output$t_src <- renderDT(tbl(A$sources, n = 8))
  output$t_mac <- renderDT(tbl(A$macro[, c("Indicator","Value","Unit","Reference_Date")], n = 8))
  output$t_chk <- renderDT(tbl(A$checks, n = 8))
}
shinyApp(ui, server)
