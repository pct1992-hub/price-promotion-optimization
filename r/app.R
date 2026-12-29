# Price and Promotion Planner (Shiny)
# Author: Peter Thompson
# Run from the project folder: Rscript -e 'shiny::runApp("r/app.R")'
# The app reads only the estimates and item averages in shared/. It never needs the raw data.

library(shiny); library(bslib); library(ggplot2)
root <- if (dir.exists("shared")) "." else ".."
source(file.path(root, "r", "plan_functions.R")); source(file.path(root, "r", "app_functions.R"))
P <- load_plan_data(file.path(root, "shared")); DRAWS <- load_draws(file.path(root, "shared"))
START <- default_settings(P); ITEMS <- setNames(1:11, P$inp$name)
BLUE <- "#257de0"; GREY <- "#a9adb3"; LIGHT <- "#d5d8dc"; INK <- "#191919"; QUIET <- "#666666"

# ---- Formatting ----
tidy <- function(x, d = 0) round(x + sign(x) * 1e-9, d) + 0                    # halves round away from zero, so both apps show the same number
usd <- function(x, d = 0) { r <- tidy(x, d); paste0(ifelse(r < 0, "-", ""), "$", formatC(abs(r), format = "f", digits = d, big.mark = ",")) }
signed <- function(x, d = 0) paste0(ifelse(tidy(x, d) > 0, "+", ""), usd(x, d))
count <- function(x) { r <- tidy(x); paste0(ifelse(r > 0, "+", ""), formatC(r, format = "f", digits = 0, big.mark = ",")) }
pct <- function(x, d = 1) { r <- tidy(x, d); paste0(ifelse(r > 0, "+", ""), formatC(r, format = "f", digits = d), "%") }
box <- function(label, value, note = NULL, tone = "") div(class = paste("result", tone), div(class = "result-label", label), div(class = "result-value", value), div(class = "result-note", note))
boxes <- function(...) div(class = "results", ...)
data_table <- function(head, rows, bold_last = FALSE) div(class = "table-responsive", tags$table(class = paste("table plan-table", if (bold_last) "bold-last"),
  tags$thead(tags$tr(lapply(head, tags$th))), tags$tbody(lapply(rows, function(r) tags$tr(lapply(r, tags$td))))))
gain_bars <- function(v) {                                                     # one bar per assumption, largest gain first
  v <- v[!is.na(v$gain), ]; v <- v[order(-v$gain), ]; yours <- v$case == "Your Settings"; low <- min(0, v$gain); size <- max(0, v$gain) - low; if (size == 0) size <- 1
  words <- ifelse(yours, "start", ifelse(v$prices_changed == 0, "same prices", ifelse(v$prices_changed == 1, "1 different price", paste(v$prices_changed, "different prices"))))
  div(class = "bars", style = sprintf("--start:%.4f", (v$gain[yours] - low) / size), lapply(seq_len(nrow(v)), function(k) tagList(div(class = "bar-name", v$case[k]),
    div(class = "bar-track", style = sprintf("--from:%.4f;--size:%.4f", (min(0, v$gain[k]) - low) / size, abs(v$gain[k]) / size), div(class = paste("bar", if (yours[k]) "yours")), div(class = "bar-value", sprintf("%s (%s)", usd(v$gain[k]), words[k]))))))
}
hint <- function(...) div(class = "hint", ...)
message_box <- function(kind, ...) div(class = paste("note", kind), role = "status", ...)
look <- theme_minimal(base_size = 14) + theme(text = element_text(colour = INK), axis.text = element_text(colour = QUIET), axis.title = element_text(colour = QUIET, size = 12),
  panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e7e7e7"), plot.title.position = "plot", legend.position = "none")

css <- "
body{font-family:system-ui,-apple-system,'Segoe UI',Roboto,sans-serif}
.app-head{padding:1rem 1.5rem .9rem;border-bottom:1px solid #e3e5e8;width:100%}.app-title{font-size:1.25rem;font-weight:650;margin:0}.app-sub{color:#666;font-size:.85rem}
.hint{color:#666;font-size:.8rem;line-height:1.35;margin:-.55rem 0 1rem}
.shiny-input-container{margin-bottom:.8rem}.control-label{font-weight:550;font-size:.9rem}
.results{display:grid;grid-template-columns:repeat(auto-fit,minmax(145px,1fr));gap:.75rem;margin:1rem 0}
.result{border:1px solid #e3e5e8;border-radius:.6rem;padding:.8rem 1rem;background:#fff}
.result.lead{border-color:#257de0;background:#f3f8fe}
.result-label{font-size:.8rem;color:#555}.result-value{font-size:1.5rem;font-weight:650;line-height:1.3;font-variant-numeric:tabular-nums}.result-note{font-size:.8rem;color:#666}
.note{border-radius:.5rem;padding:.65rem .9rem;margin:.75rem 0;font-size:.9rem;border-left:4px solid}
.note.changed{background:#eef5fd;border-color:#257de0}.note.warn{background:#fff6e0;border-color:#d28e05}.note.stop{background:#fdecec;border-color:#c93636}
.note ul{margin:.25rem 0 0;padding-left:1.1rem}
.plan-table{font-variant-numeric:tabular-nums;font-size:.9rem;margin-bottom:.5rem}.plan-table th{font-weight:600;color:#555;font-size:.8rem;vertical-align:bottom}
.plan-table th:not(:first-child),.plan-table td:not(:first-child){text-align:right}.plan-table.bold-last tr:last-child td{font-weight:650;border-top:2px solid #bbb}
.price-grid{display:grid;grid-template-columns:repeat(auto-fill,minmax(205px,1fr));gap:0 1rem}
.weeks-grid{display:grid;grid-template-columns:1fr 1fr;gap:0 .75rem}.weeks-grid .control-label{font-size:.78rem;font-weight:450}
.actions{display:flex;flex-wrap:wrap;gap:.5rem;margin-bottom:.5rem}.actions .shiny-input-container{margin:0;width:100%}.actions .form-group .btn,.actions .form-group .form-control{font-size:.8rem;padding:.3rem .6rem}
h2{font-size:1.2rem;font-weight:650;margin-top:1rem}h3{font-size:1rem;font-weight:650;margin-top:1.4rem}
.split{display:flex;gap:2px;height:2.2rem;margin-top:.5rem}.split div:first-child{border-radius:.3rem 0 0 .3rem}.split div:last-child{border-radius:0 .3rem .3rem 0}
.split-key{display:flex;flex-wrap:wrap;gap:.25rem 1.5rem;margin:.5rem 0 1rem;font-size:.9rem}.split-key strong{margin:0 .35rem}.dot{display:inline-block;width:.75rem;height:.75rem;border-radius:50%;vertical-align:-1px}
.bars{display:grid;grid-template-columns:max-content 1fr;align-items:center;column-gap:.75rem;margin:.75rem 0;font-size:.9rem;--span:72%}.bar-name{text-align:right;color:#666}
.bar-track{position:relative;height:2.2rem}.bar-track::before{content:'';position:absolute;top:0;bottom:0;left:calc(var(--start)*var(--span));border-left:1px dashed #888}
.bar{position:absolute;top:.35rem;bottom:.35rem;left:calc(var(--from)*var(--span));width:calc(var(--size)*var(--span));background:#a9adb3;border-radius:0 .2rem .2rem 0}.bar.yours{background:#257de0}
.bar-value{position:absolute;top:.35rem;line-height:1.5rem;left:calc((var(--from) + var(--size))*var(--span) + .4rem);background:#fff;padding:0 .15rem;white-space:nowrap;font-variant-numeric:tabular-nums}
@media(max-width:700px){.bars{grid-template-columns:1fr;--span:46%}.bar-name{text-align:left;margin-top:.35rem}}
#goal-label{position:absolute;width:1px;height:1px;overflow:hidden;clip-path:inset(50%);margin:0}
.recalculating{opacity:.45;transition:opacity .2s}
"

# ---- Page ----
ui <- page_sidebar(
  window_title = "Price and Promotion Planner", theme = bs_theme(version = 5, primary = "#1d6ac4"), fillable = FALSE, lang = "en",
  title = div(class = "app-head", h1(class = "app-title", "Price and Promotion Planner"), div(class = "app-sub", "Orange juice in 83 Chicago-area supermarkets, 1990 to 1992. By Peter Thompson.")),
  tags$head(tags$style(HTML(css)), tags$link(rel = "icon", href = "data:,")),
  sidebar = sidebar(width = 350, open = "desktop",
    div(class = "actions", actionButton("reset", "Reset", class = "btn-sm btn-outline-secondary"), downloadButton("save_inputs", "Save Inputs", class = "btn-sm btn-outline-secondary", icon = NULL),
        fileInput("load_inputs", NULL, buttonLabel = "Load Inputs", placeholder = "No file chosen", accept = ".json")),
    accordion(open = c("Goal", "Limits"),
      accordion_panel("Goal",
        radioButtons("goal", span(class = "visually-hidden", "Goal"), c("Profit" = "profit", "Sales" = "sales", "Volume, Without Losing Profit" = "volume")), hint("What the recommended prices try to raise for the whole category.")),
      accordion_panel("Limits",
        sliderInput("max_change", "Largest Price Change", 5, 20, START$max_change, 1, post = "%", ticks = FALSE), hint("How far any regular price can move from today."),
        sliderInput("max_volume_loss", "Most Volume the Plan Can Lose", 0, 10, START$max_volume_loss, .5, post = "%", ticks = FALSE), hint("Category ounces, compared with current prices."),
        input_switch("pack_rule", "Larger Packs Cost No More per Ounce", TRUE), hint("Compares pack sizes within a brand."),
        input_switch("store_brand_rule", "Store Brand Costs Less Than National Brands", TRUE), hint("Per ounce. Florida Gold is left out, because it already sells below the store brand."),
        selectizeInput("hold", "Hold an Item's Price", ITEMS, START$hold, multiple = TRUE), hint("Held items keep today's price. Citrus Hill starts held because it was being withdrawn.")),
      accordion_panel("Costs and Supplier Support",
        selectInput("cost_item", "Item Whose Cost Changes", c("All Items" = 0, ITEMS)), sliderInput("cost_change", "Wholesale Cost Change", -20, 20, 0, 1, post = "%", ticks = FALSE), hint("Raises or lowers what the store pays."),
        sliderInput("supplier_share", "Supplier Share of Each Discount", 0, 100, 0, 5, post = "%", ticks = FALSE), hint("How much of each promotion discount the supplier pays. The data doesn't show this.")),
      accordion_panel("Promotions",
        radioButtons("promo_prices", "When a Regular Price Changes, Promotions", c("Keep the Same Price in Dollars" = "dollars", "Keep the Same Percent Off" = "percent")), hint("At the starting settings, this choice changes the expected gain more than any other."),
        div(class = "control-label", "Weeks on Promotion per Quarter"), hint(style = "margin-top:.1rem", "Out of 13 weeks. Starts at last year's rate."),
        div(class = "weeks-grid", lapply(1:11, function(i) numericInput(paste0("weeks", i), P$inp$name[i], START$promo_weeks[i], 0, 13, .5)))),
      accordion_panel("Shopper Response",
        sliderInput("sensitivity", "Sensitivity to Price", .5, 1.5, 1, .05, post = "x", ticks = FALSE), hint("1x is the model's estimate. Higher means that shoppers react more to price."),
        sliderInput("switching", "Switching Between Items", 0, 1.5, 1, .05, post = "x", ticks = FALSE), hint("1x is the model's estimate. Lower means that more of a promotion's volume is new."),
        tags$details(tags$summary(class = "control-label", "Advanced"), div(style = "margin-top:.75rem",
          checkboxInput("own_pull", "Set the Volume Pulled Forward Myself", FALSE),
          conditionalPanel("input.own_pull", sliderInput("pull_share", "New Volume Pulled Forward", 0, 60, round(100 * P$pull / P$growth), 5, post = "%", ticks = FALSE)), hint("The share of new category volume borrowed from the next week.")))))),
  uiOutput("changed"),
  navset_underline(id = "tab",
    nav_panel("Recommended Prices", uiOutput("plan")),
    nav_panel("Your Prices", h2("Try Your Own Prices"), p("Change any regular price to see the effect on volume, sales, and profit."),
      div(class = "actions", actionButton("use_plan", "Use Recommended Prices", class = "btn-sm btn-outline-primary"), actionButton("use_current", "Back to Current Prices", class = "btn-sm btn-outline-secondary")),
      div(class = "price-grid", lapply(1:11, function(i) numericInput(paste0("price", i), P$inp$name[i], START$prices[i], .5, 10, .05))), uiOutput("own")),
    nav_panel("Test a Promotion", h2("Test One Promotion"), p("One item goes on promotion for one week, while every other item stays at its current regular price."),
      layout_columns(col_widths = breakpoints(sm = 12, lg = c(4, 5, 3)), selectInput("promo_item", "Item", ITEMS, START$promo_item), sliderInput("promo_cut", "Discount", 5, floor(100 * P$inp$deepest_cut[START$promo_item]), START$promo_cut, 1, post = "%", ticks = FALSE),
        div(style = "padding-top:1.6rem", input_switch("promo_ad", "Advertised", TRUE))), uiOutput("promo"),
      h3("Where the Extra Volume Comes From"), uiOutput("promo_split"), h3("Category Profit by Supplier Share"), plotOutput("promo_profit", height = 260)),
    nav_panel("What Matters Most", h2("Which Assumption Changes the Plan Most?"), p("Changes one assumption at a time from your settings and finds the best plan again. This takes about 15 seconds, or up to two minutes with wide limits."),
      actionButton("run_cases", "Compare Assumptions", class = "btn-primary"), uiOutput("cases")),
    nav_panel("About", div(style = "max-width:46rem", h2("How It Works"),
      p("The planner uses weekly sales of 11 orange juice items. The model first estimates which item shoppers buy, then how much juice the store sells in total. The planner searches realistic prices, ending in 5 or 9, for the best plan within your limits."),
      p("Dollar amounts are per store per week. Ranges show the middle 90% of results from 200 random samples of stores and weeks."),
      h3("What It Can't Tell You"), tags$ul(tags$li("These are estimates of how shoppers respond, not proof of cause. Test a change in a few stores first."), tags$li("The data is from one supermarket chain, 1990 to 1992. The numbers don't apply to today's stores."),
        tags$li("The ranges don't cover errors in the model, costs, or supplier share."), tags$li("The model assumes that promotions bring in new volume at the same rate for every item, so it can't rank items on that."),
        tags$li("Profit is the store's. It doesn't show whether a promotion paid off for a brand, and it leaves out the cost of ads."), tags$li("For single items, simpler methods sometimes predict better. The planner is stronger on category totals.")),
      h3("Data"), p("orangeJuice, from the bayesm R package. Montgomery (1997), ", em("Marketing Science"), " 16(4), 315-337. Provided by the Kilts Center, Chicago Booth. The app holds only estimates and item averages."))))
)

server <- function(input, output, session) {
  # ---- Settings ----
  numbers <- function(prefix, start) sapply(1:11, function(i) { v <- input[[paste0(prefix, i)]]; if (is.null(v) || is.na(v)) start[i] else v })
  raw <- reactive({ req(input$goal); list(goal = input$goal, max_change = input$max_change, max_volume_loss = input$max_volume_loss, pack_rule = isTRUE(input$pack_rule), store_brand_rule = isTRUE(input$store_brand_rule),
    hold = as.numeric(input$hold), cost_item = as.numeric(input$cost_item), cost_change = input$cost_change, supplier_share = input$supplier_share, promo_prices = input$promo_prices,
    promo_weeks = pmin(13, pmax(0, numbers("weeks", START$promo_weeks))), sensitivity = input$sensitivity, switching = input$switching, pull_share = if (isTRUE(input$own_pull)) input$pull_share) })
  settings <- debounce(raw, 700)
  assumed <- reactive(assumptions_from(modifyList(START, settings(), keep.null = TRUE), P))
  # Results that don't depend on the limits keep their value when only a limit changes.
  terms <- reactive(scenario(P, assumed()))
  own_prices <- debounce(reactive(pmin(10, pmax(.5, numbers("price", START$prices)))), 500)
  everything <- function() c(raw(), list(prices = isolate(numbers("price", START$prices)), promo_item = as.numeric(input$promo_item), promo_cut = input$promo_cut, promo_ad = isTRUE(input$promo_ad)))

  show_settings <- function(s) {
    for (n in c("goal", "promo_prices")) updateRadioButtons(session, n, selected = s[[n]])
    for (n in c("max_change", "max_volume_loss", "cost_change", "supplier_share", "sensitivity", "switching")) updateSliderInput(session, n, value = s[[n]])
    for (n in c("pack_rule", "store_brand_rule", "promo_ad")) update_switch(n, value = s[[n]])
    updateSelectizeInput(session, "hold", selected = if (length(s$hold)) s$hold else character()); updateSelectInput(session, "cost_item", selected = s$cost_item)
    for (i in 1:11) { updateNumericInput(session, paste0("weeks", i), value = s$promo_weeks[i]); updateNumericInput(session, paste0("price", i), value = s$prices[i]) }
    updateCheckboxInput(session, "own_pull", value = !is.null(s$pull_share)); if (!is.null(s$pull_share)) updateSliderInput(session, "pull_share", value = s$pull_share)
    updateSelectInput(session, "promo_item", selected = s$promo_item); updateSliderInput(session, "promo_cut", max = floor(100 * P$inp$deepest_cut[s$promo_item]), value = s$promo_cut)
  }
  observeEvent(input$reset, show_settings(START))
  output$save_inputs <- downloadHandler("planner_inputs.json", function(file) writeLines(settings_to_json(everything()), file))
  observeEvent(input$load_inputs, { s <- settings_from_json(paste(readLines(input$load_inputs$datapath, warn = FALSE), collapse = "\n"), P)
    if (!is.null(s$error)) showNotification(s$error, type = "error", duration = 10) else { show_settings(s); showNotification("Inputs loaded.", type = "message") } })
  output$changed <- renderUI({ v <- changed_assumptions(modifyList(START, settings(), keep.null = TRUE), P)
    if (length(v)) message_box("changed", strong("These results use your assumptions, not only the model's estimates."), tags$ul(lapply(v, tags$li))) })

  # ---- Recommended prices ----
  plan <- reactive(best_plan(P$inp, terms(), assumed()))
  gains <- reactive({ req(plan()); withProgress(message = "Checking the plan on 200 samples", value = 0, gain_by_sample(plan(), P, assumed(), DRAWS, function(k) setProgress(k))) })
  item_rows <- function(d, note) c(lapply(1:11, function(i) list(d$name[i], usd(d$current_price[i], 2), usd(d$price[i], 2), if (abs(d$change_percent[i]) < .005) "No change" else pct(d$change_percent[i]),
      count(d$cartons[i] - d$cartons_now[i]), signed(d$sales[i] - d$sales_now[i]), signed(d$profit[i] - d$profit_now[i]), note[i])),
    list(list("Category", "", "", "", "", signed(sum(d$sales - d$sales_now)), signed(sum(d$profit - d$profit_now)), "")))
  HEAD <- c("Item", "Current Price", "New Price", "Change", "Cartons", "Sales", "Profit", "")
  output$plan <- renderUI({
    a <- assumed(); b <- plan(); if (is.null(b)) return(message_box("stop", strong("No plan meets these limits. "), why_no_plan(P, a)))
    d <- compare_plan(b, P, terms()); cand <- candidate_prices(P$inp, a); g <- gains(); q <- quantile(g, c(.05, .95)); gain <- sum(d$profit - d$profit_now); now <- P$inp$current_price
    at_limit <- (b > now + 1e-9 & b >= sapply(cand, max) - 1e-9) | (b < now - 1e-9 & b <= sapply(cand, min) + 1e-9)
    note <- ifelse(1:11 %in% a$hold, "Held", ifelse(at_limit, "At its limit", ""))
    tagList(h2("Best Plan Within Your Limits"),
      boxes(box("Expected Profit Gain", signed(gain), sprintf("%s, per store per week", pct(100 * gain / sum(d$profit_now))), "lead"), box("90% Range", sprintf("%s to %s", usd(q[1]), usd(q[2])), "From 200 random samples"),
        box("Beats Current Prices", sprintf("%d of 200", sum(g > 0)), "Random samples"), box("Category Volume", pct(100 * (sum(d$ounces) / sum(d$ounces_now) - 1)), "Ounces"), box("Category Sales", pct(100 * (sum(d$sales) / sum(d$sales_now) - 1)), "Dollars")),
      if (any(at_limit)) message_box("warn", sprintf("%d of the %d price changes stop at a limit. That is the math pushing against your limits, not evidence that those are the right prices.", sum(at_limit), sum(abs(b - now) > 1e-9))),
      data_table(HEAD, item_rows(d, note), TRUE), hint(style = "margin-top:.25rem", "Changes in cartons, sales, and profit are per store per week. An item's profit can change because shoppers switch to it or away from it."),
      downloadButton("save_plan", "Download Plan (CSV)", class = "btn-sm btn-outline-primary", icon = NULL), h3("Expected Gain Across 200 Samples"), plotOutput("gain_plot", height = 230), hint(style = "margin-top:.25rem", "Blue marks the middle 90% of samples. The dashed line is no gain. The range covers sampling error only. It doesn't cover the assumptions, or the chance that the model itself is wrong."))
  })
  output$gain_plot <- renderPlot({ g <- gains(); q <- quantile(g, c(.05, .95)); h <- hist(g, breaks = seq(min(g), max(g), length.out = 26), plot = FALSE); d <- data.frame(mid = h$mids, n = h$counts, inside = h$mids >= q[1] & h$mids <= q[2])
    ggplot(d, aes(mid, n, fill = inside)) + geom_col(width = diff(h$breaks)[1], colour = "white", linewidth = .5) + scale_fill_manual(values = c("FALSE" = LIGHT, "TRUE" = BLUE)) + geom_vline(xintercept = 0, colour = QUIET, linetype = 2) +
      scale_x_continuous(labels = function(v) usd(v)) + labs(x = "Gain in Weekly Profit per Store", y = "Samples") + look + theme(plot.margin = margin(5, 20, 5, 5)) }, res = 96, alt = "Histogram of the expected gain in weekly profit per store across 200 random samples")
  csv <- function(d) data.frame(Item = d$name, "Current Price" = d$current_price, "New Price" = d$price, "Change (%)" = tidy(d$change_percent, 2), "Cartons Now" = tidy(d$cartons_now, 2), "Cartons" = tidy(d$cartons, 2),
    "Sales Now" = tidy(d$sales_now, 2), "Sales" = tidy(d$sales, 2), "Profit Now" = tidy(d$profit_now, 2), "Profit" = tidy(d$profit, 2), check.names = FALSE)
  output$save_plan <- downloadHandler("recommended_prices.csv", function(file) write.csv(csv(compare_plan(plan(), P, terms())), file, row.names = FALSE))

  # ---- Your prices ----
  set_prices <- function(v) for (i in 1:11) updateNumericInput(session, paste0("price", i), value = v[i])
  observeEvent(input$use_plan, if (is.null(plan())) showNotification("No plan meets these limits.", type = "error") else set_prices(plan())); observeEvent(input$use_current, set_prices(START$prices))
  output$own <- renderUI({ v <- own_prices(); d <- compare_plan(v, P, terms()); change <- function(x) 100 * (sum(d[[x]]) / sum(d[[paste0(x, "_now")]]) - 1); w <- range_warnings(v, P); a <- assumed(); a$pack_rule <- a$store_brand_rule <- TRUE
    pack <- a; pack$store_brand_rule <- FALSE; store <- a; store$pack_rule <- FALSE; breaks <- c(if (!rules_met(v, P$inp, pack)) "A larger pack costs more per ounce than a smaller one of the same brand.", if (!rules_met(v, P$inp, store)) "The store brand costs as much per ounce as a national brand, or more.")
    tagList(boxes(box("Profit", signed(sum(d$profit - d$profit_now)), paste0(pct(change("profit")), ", per store per week"), "lead"), box("Sales", signed(sum(d$sales - d$sales_now)), pct(change("sales"))), box("Category Volume", pct(change("ounces")), "Ounces")),
      if (length(w)) message_box("warn", strong("Outside the data."), tags$ul(lapply(w, tags$li))), if (length(breaks)) message_box("warn", strong("These prices break a price rule."), tags$ul(lapply(breaks, tags$li))),
      data_table(HEAD[1:7], lapply(item_rows(d, rep("", 11)), function(r) r[1:7]), TRUE), downloadButton("save_own", "Download Your Prices (CSV)", class = "btn-sm btn-outline-primary", icon = NULL)) })
  output$save_own <- downloadHandler("your_prices.csv", function(file) write.csv(csv(compare_plan(own_prices(), P, terms())), file, row.names = FALSE))

  # ---- One promotion ----
  observeEvent(input$promo_item, { top <- floor(100 * P$inp$deepest_cut[as.numeric(input$promo_item)]); updateSliderInput(session, "promo_cut", max = top, value = min(input$promo_cut, top)) }, ignoreInit = TRUE)
  tested <- reactive({ t <- terms(); run <- function(share) { t$supplier <- share; one_promotion(as.numeric(input$promo_item), input$promo_cut / 100, as.numeric(isTRUE(input$promo_ad)), t) }
    none <- run(0)$category_profit; all <- run(1)$category_profit; list(now = run(t$supplier), none = none, all = all, need = -none / (all - none), share = t$supplier) })
  output$promo <- renderUI({ r <- tested(); o <- r$now; k <- as.numeric(input$promo_item); need <- if (r$need <= 0) "None" else if (r$need > 1) "Over 100%" else sprintf("%.0f%%", 100 * r$need)
    tagList(boxes(box("Category Profit", signed(o$category_profit), sprintf("Per store, if the supplier pays %.0f%% of the discount", 100 * r$share), "lead"), box("Supplier Share to Break Even", need, if (r$need > 1) "It loses money even if the supplier pays it all" else "Share of the discount"),
        box("Expected Lift", pct(100 * o$lift, 0), sprintf("%s extra cartons", formatC(o$own_ounces / P$inp$ounces[k], format = "f", digits = 0, big.mark = ","))),
        box("Break-Even Lift", if (is.finite(o$break_even_lift)) pct(100 * o$break_even_lift, 0) else "None", if (is.finite(o$break_even_lift)) "Covers the discount on this item alone" else "Each carton sells at a loss")),
      hint(style = "margin-top:0", sprintf("Promotion price: %s. Discounts stop at the deepest cut seen for this item. The cost of the ad isn't counted.", usd(P$inp$current_price[k] * (1 - input$promo_cut / 100), 2)))) })
  output$promo_split <- renderUI({ o <- tested()$now; if (o$own_ounces < 1e-9) return(NULL); share <- 100 * c(o$new, o$from_others, o$from_later) / o$own_ounces; part <- c("New to the Category", "From Other Items", "From Next Week"); fill <- c(BLUE, GREY, LIGHT)
    tagList(div(class = "split", `aria-hidden` = "true", lapply(1:3, function(k) div(style = sprintf("width:%.2f%%;background:%s", share[k], fill[k])))),
      div(class = "split-key", lapply(1:3, function(k) div(span(class = "dot", style = paste0("background:", fill[k])), strong(sprintf("%.0f%%", share[k])), part[k])))) })
  output$promo_profit <- renderPlot({ r <- tested(); d <- data.frame(share = 0:100, profit = r$none + (0:100) / 100 * (r$all - r$none))
    ggplot(d, aes(share, profit)) + geom_hline(yintercept = 0, colour = QUIET, linetype = 2) + geom_line(colour = BLUE, linewidth = 1) + annotate("point", x = 100 * r$share, y = r$now$category_profit, colour = BLUE, size = 3.5) +
      annotate("text", x = 100 * r$share, y = r$now$category_profit, label = paste0("  ", signed(r$now$category_profit), "  "), hjust = if (r$share > .8) 1 else 0, vjust = 1.6, colour = INK, size = 4) +
      scale_x_continuous(labels = function(v) paste0(v, "%")) + scale_y_continuous(labels = function(v) usd(v), expand = expansion(mult = .15)) + labs(x = "Supplier Share of the Discount", y = "Category Profit") + look + theme(panel.grid.major.y = element_line(colour = "#e7e7e7"), panel.grid.major.x = element_blank()) },
    res = 96, alt = "Line showing the change in category profit as the supplier pays more of the discount")

  # ---- What matters most ----
  cases <- eventReactive(input$run_cases, { s <- modifyList(START, settings(), keep.null = TRUE); list(settings = s, rows = withProgress(message = "Finding the best plan for", value = 0, compare_assumptions(s, P, function(k, n) setProgress(k, detail = n)))) })
  output$cases <- renderUI({ v <- cases(); if (is.null(v$rows)) return(message_box("stop", strong("No plan meets these limits. "), why_no_plan(P, assumptions_from(v$settings, P)))); top <- v$rows[1, ]
    tagList(if (!identical(v$settings, modifyList(START, settings(), keep.null = TRUE))) message_box("warn", "Your settings have changed since this comparison. Run it again to update it."),
      message_box("changed", sprintf("Biggest effect: \"%s\" moves the expected gain from %s to %s, and changes %d of the 11 prices.", top$case, usd(v$rows$gain[v$rows$case == "Your Settings"]), usd(top$gain), top$prices_changed)), h3("Expected Gain of the Best Plan, One Change at a Time"), gain_bars(v$rows), hint(style = "margin-top:.25rem", "Gain in weekly profit per store. The dashed line is your settings.")) })
}
shinyApp(ui, server)
