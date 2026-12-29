# Build the portfolio page (index.html) and its cover image from the saved results.
# Run from the project folder: Rscript report/portfolio_page.R
library(ggplot2)

# The hosted apps. An empty address shows as "Coming Soon."
links <- list(shiny = "https://pct1992-price-promotion-optimization.share.connect.posit.cloud/",
              streamlit = "https://pct1992-price-promotion-optimization.streamlit.app/",
              github = "https://github.com/pct1992-hub/price-promotion-optimization")

result <- function(name, folder = "data/processed") read.csv(file.path(folder, paste0(name, ".csv")))
tidy <- function(x, d = 0) round(x + sign(x) * 1e-9, d) + 0
pct <- function(x, d = 0) paste0(formatC(tidy(100 * x, d), format = "f", digits = d), "%")
usd <- function(x) paste0(ifelse(tidy(x) < 0, "-", ""), "$", formatC(abs(tidy(x)), format = "f", digits = 0, big.mark = ","))
big <- function(x) format(x, big.mark = ",")

promos <- result("promotions"); typical <- result("promotion_typical"); even <- result("break_even_supplier_share"); plans <- result("plan_comparison"); ranges <- result("plan_uncertainty")
versions <- read.csv("comparison/r_vs_python.csv", check.names = FALSE); inp <- result("plan_inputs", "shared")
ads <- typical[typical$advertised == 1, ]; ads <- merge(ads, even[even$advertised == 1, c("item", "low", "high")], by = "item"); ads <- ads[order(ads$break_even_supplier_share), ]; need <- ads$break_even_supplier_share
split <- colMeans(ads[, c("new_ounces", "switched_ounces", "pulled_forward_ounces")] / ads$extra_ounces)
pays <- c(mean(promos$profit_0 > 0), mean(promos$profit_50 > 0), mean(promos$profit_100 > 0))
plan <- plans[plans$plan == "Recommended Prices", ]; range <- ranges[ranges$plan == "recommended", ]; other <- plans$profit_change[plans$plan == "Best Plan if Promotion Prices Move With Regular Prices"]

# Claims made in words. The page won't build if one of them stops being true.
stopifnot(ads$name[1] == "Tropicana 64 oz", ads$name[11] == "Florida Gold 64 oz", need[11] > 1, ads$low[11] > 1, sum(need > .5) == 8, nrow(inp) == 11, pays[1] < .02, split["new_ounces"] < .5, max(versions$`Largest Gap`) < 1e-8)

stopifnot(all(c("cut", "profit_50") %in% names(ads)), all(ads$cut > 0 & ads$cut < 1))

# The chart, drawn as HTML so that it stays readable on a phone
top <- 2.1; at <- function(v) sprintf("%.2f%%", 100 * v / top); esc <- function(x) gsub(" oz", "&nbsp;oz", gsub("'", "&rsquo;", x))
row <- sprintf('<div class="row" tabindex="0"><span class="name">%s</span><span class="track"><i class="range" style="left:%s;width:%s"></i><i class="dot" style="left:%s"></i><b style="left:%s">%s</b></span><span class="tip"><strong>%s</strong><br>Supplier must pay: %s (range %s to %s)<br>Average discount: %s<br>Change in category profit per store if the supplier pays half: <span style="white-space:nowrap">%s</span></span></div>',
  esc(ads$name), at(ads$low), at(ads$high - ads$low), at(need), at(need), pct(need), esc(ads$name), pct(need), pct(ads$low), pct(ads$high), pct(ads$cut), usd(ads$profit_50))
ticks <- c(0, .5, 1, 1.5, 2); grid <- paste0(sprintf('<i class="grid%s" style="left:%s"></i>', ifelse(ticks == 1, " all", ""), at(ticks)), collapse = ""); axis <- paste0(sprintf('<span style="left:%s">%s</span>', at(ticks), pct(ticks)), collapse = "")
cells <- sprintf("<tr><td>%s</td><td>%s</td><td>%s to %s</td><td>%s</td></tr>", esc(ads$name), pct(need), pct(ads$low), pct(ads$high), pct(ads$cut))
button <- function(label, url, main = FALSE) if (nzchar(url)) sprintf('<a class="button%s" href="%s">%s</a>', if (main) " main" else "", url, label) else sprintf('<span class="button soon">%s <small>Coming Soon</small></span>', label)

buttons <- c(button("Try the Shiny App", links$shiny, TRUE), button("Try the Streamlit App", links$streamlit), button("Read the Report", "report/price_promotion_report.html", !nzchar(links$shiny)), button("One-Page Recommendation", "report/one_page_recommendation.pdf"), button("GitHub", links$github))

page <- c('<!DOCTYPE html>', '<html lang="en">', '<head>', '<meta charset="utf-8">', '<meta name="viewport" content="width=device-width, initial-scale=1">', '<title>Which Promotions Pay Off? Price and Promotion Optimization for Orange Juice</title>', '<meta name="author" content="Peter Thompson">',
sprintf('<meta name="description" content="Most orange juice promotions only raise the store&rsquo;s profit if the supplier pays for a large share of the discount. A pricing model in R and Python, using sales from 83 supermarkets.">'), '<style>',
'* { box-sizing: border-box; }
body { margin: 0; background: #fff; color: #191919; font: 17px/1.6 system-ui, -apple-system, "Segoe UI", Roboto, sans-serif; }
main { max-width: 800px; margin: 0 auto; padding: 56px 24px 72px; }
.over { color: #666; margin: 0 0 6px; }
h1 { font-size: 2.5rem; line-height: 1.15; margin: 0 0 8px; letter-spacing: -.01em; }
.by { color: #666; margin: 0 0 28px; }
.lead { font-size: 1.25rem; line-height: 1.45; font-weight: 600; margin: 0 0 14px; }
h2 { font-size: 1.4rem; line-height: 1.3; margin: 48px 0 12px; }
h3 { font-size: 1.02rem; margin: 0 0 4px; }
p { margin: 0 0 14px; } li { margin: 0 0 10px; } ul { padding-left: 22px; }
a { color: #1d6ac4; } a:focus-visible, .row:focus-visible, summary:focus-visible { outline: 2px solid #257de0; outline-offset: 3px; }
.stats { display: grid; grid-template-columns: repeat(3, 1fr); gap: 20px; margin: 10px 0 8px; }
.stats strong { display: block; font-size: 2.3rem; line-height: 1.15; font-weight: 700; }
.stats .hit { color: #1d6ac4; }
.stats span, .note { color: #666; font-size: .92rem; }
.buttons { display: flex; flex-wrap: wrap; gap: 10px; margin: 28px 0 0; }
.button { display: inline-block; padding: 9px 16px; border: 1px solid #c9ced6; border-radius: 8px; text-decoration: none; color: #191919; font-size: .97rem; }
a.button:hover { border-color: #1d6ac4; color: #1d6ac4; } a.main { background: #1d6ac4; border-color: #1d6ac4; color: #fff; } a.main:hover { background: #175aa8; color: #fff; }
.wake { margin-top: 12px; }
.soon { color: #666; background: #f6f7f8; border-color: #e3e5e8; } .soon small { margin-left: 4px; }
.chart { margin: 18px 0 6px; font-size: .92rem; }
.row, .axis { display: grid; grid-template-columns: 200px 1fr; position: relative; }
.row { height: 38px; align-items: center; } .row:hover .name, .row:focus .name { color: #1d6ac4; }
.track { position: relative; height: 100%; }
.track i, .track b { position: absolute; }
.range { height: 6px; border-radius: 3px; background: #a9adb3; top: 23px; }
.dot { width: 13px; height: 13px; border-radius: 50%; background: #257de0; border: 2px solid #fff; margin-left: -6.5px; top: 19.5px; }
.track b { transform: translateX(-50%); top: 0; font-size: .82rem; font-weight: 600; line-height: 1.3; }
.lines { position: absolute; left: 200px; right: 0; top: 0; bottom: 0; } .lines i { position: absolute; top: 0; bottom: 0; border-left: 1px solid #e7e7e7; } .lines .all { border-left: 1px dashed #666; }
.plot { position: relative; } .axis { height: 24px; color: #666; font-size: .84rem; } .axis div { position: relative; grid-column: 2; } .axis span { position: absolute; transform: translateX(-50%); top: 4px; }
.top { grid-column: 2; position: relative; height: 22px; color: #666; font-size: .84rem; margin-left: 200px; } .top span { position: absolute; transform: translateX(-50%); white-space: nowrap; }
.tip { display: none; position: absolute; z-index: 2; left: 200px; top: 40px; background: #191919; color: #fff; border-radius: 8px; padding: 9px 12px; font-size: .85rem; line-height: 1.45; pointer-events: none; max-width: 340px; }
.row:hover .tip, .row:focus .tip { display: block; } .row:nth-last-of-type(-n+4) .tip { top: auto; bottom: 40px; }
.title { font-weight: 600; margin: 0; } details { margin: 10px 0 0; font-size: .92rem; } summary { cursor: pointer; color: #1d6ac4; }
table { border-collapse: collapse; width: 100%; margin-top: 10px; font-variant-numeric: tabular-nums; } th, td { text-align: right; padding: 6px 0 6px 12px; border-bottom: 1px solid #e7e7e7; } th:first-child, td:first-child { text-align: left; padding-left: 0; } th { color: #555; font-weight: 600; vertical-align: bottom; }
@media (max-width: 600px) { main { padding: 32px 18px 56px; } h1 { font-size: 2rem; } .stats { gap: 12px; } .stats strong { font-size: 1.75rem; } .stats span { font-size: .82rem; line-height: 1.35; display: block; }
  .row, .axis { grid-template-columns: 112px 1fr; } .row { height: 44px; } .name { font-size: .82rem; line-height: 1.2; padding-right: 8px; } .range { top: 27px; } .dot { top: 23.5px; } .track b { top: 4px; } .lines { left: 112px; } .top { margin-left: 112px; } .tip { left: 0; right: 0; max-width: none; top: 46px; } .row:nth-last-of-type(-n+4) .tip { bottom: 46px; } }
</style>', '</head>', '<body>', '<main>',
'<p class="over">Price and Promotion Optimization for Orange Juice</p>', '<h1>Which Promotions Pay Off?</h1>', '<p class="by">By Peter Thompson</p>',
'<p class="lead">Most promotions only raise the store&rsquo;s profit if the supplier pays for a large share of the discount.</p>',
'<p>I used weekly sales of 11 orange juice items at 83 supermarkets to find which prices and promotions grow profit for the whole category, and which only move sales from one brand to another.</p>',
'<div class="buttons">', buttons[order(grepl("soon", buttons))], '</div>',
'<p class="note wake">In the apps, change the costs, supplier share, shopper response, or limits, and see a new recommendation. If an app has been idle, it needs a moment to start. The Shiny app opens by itself. If the Streamlit app says it&rsquo;s asleep, click &ldquo;Yes, get this app back up!&rdquo;</p>',
'<h2>Share of Promotions Expected to Raise Category Profit</h2>',
sprintf('<div class="stats"><div><strong>%s</strong><span>if the store pays the full discount</span></div><div><strong>%s</strong><span>if the supplier pays half</span></div><div><strong class="hit">%s</strong><span>if the supplier pays it all</span></div></div>', pct(pays[1]), pct(pays[2]), pct(pays[3])),
sprintf('<p class="note">Model estimates for %s promotions, counting the week after each one.</p>', nrow(promos)),
'<h2>How Much the Supplier Has to Pay</h2>', sprintf('<p>Advertised Tropicana 64 oz comes closest to paying for itself. Florida Gold loses money even if the supplier pays the whole discount. Eight of the 11 items need the supplier to pay more than half.</p>'),
'<p class="title">Share of the Discount the Supplier Must Pay for the Store to Break Even</p>',
sprintf('<div class="chart"><div class="top"><span style="left:%s">Supplier pays it all</span></div><div class="plot"><div class="lines">%s</div>', at(1), grid), row, sprintf('</div><div class="axis"><div>%s</div></div></div>', axis),
'<p class="note">Each item is advertised for one week at its average discount. Dots show the model&rsquo;s estimate, and bars show the 90% range.</p>',
'<details><summary>Show the Numbers as a Table</summary><table><thead><tr><th>Item</th><th>Supplier Must Pay</th><th>90% Range</th><th>Average Discount</th></tr></thead><tbody>', cells, '</tbody></table></details>',
'<h2>What I Found</h2>', '<ul>',
sprintf('<li><strong>Much of a promotion&rsquo;s extra volume isn&rsquo;t new.</strong> Averaged across the items when advertised, about %s is new to the category, %s comes from other items, and %s is borrowed from the next week.</li>', pct(split[1]), pct(split[2]), pct(split[3])),
sprintf('<li><strong>Small changes to regular prices are expected to add %s a week per store</strong> (%s, with a 90%% range of %s to %s), if promotion prices stay the same in dollars. If promotions keep the same percent off instead, the expected gain is %s.</li>', usd(plan$profit_change), pct(plan$profit_change_percent / 100, 1), usd(range$low), usd(range$high), usd(other)),
'<li><strong>These are estimates, not proof of cause.</strong> I would test them in a few stores before any rollout.</li>', '</ul>',
'<h2>How I Built It</h2>', '<ul>', '<li><strong>The model</strong> estimates which item shoppers buy, then how much juice the store sells in total, so sales that move between brands aren&rsquo;t counted as new.</li>',
'<li><strong>The planner</strong> searches for the best prices within limits a retailer could set, such as a 10% cap on each change and a fair price per ounce for larger packs.</li>',
sprintf('<li><strong>R and Python give the same answers.</strong> I built the model and the app in both. Across %s result tables, %s numbers match.</li>', nrow(versions), big(sum(versions$`Numbers Compared`))),
'<li><strong>The Shiny and Streamlit apps</strong> let you change the costs, supplier share, shopper response, and limits, and see a new recommendation.</li>', '</ul>',
'<h2>Before You Use These Numbers</h2>', '<ul>', '<li><strong>The data is old and local.</strong> It covers one Chicago-area chain from 1990 to 1992. The method carries over to today. The numbers don&rsquo;t.</li>',
'<li><strong>The data doesn&rsquo;t show who paid for each discount or what ads cost,</strong> so supplier funding is shown as scenarios.</li>', '<li><strong>Only orange juice is counted,</strong> not what else shoppers buy during a promotion. Competing supermarkets&rsquo; prices aren&rsquo;t in the data.</li>', '<li><strong>The profit is the retailer&rsquo;s.</strong> Nothing here shows whether a promotion paid off for a brand.</li>', '</ul>',
'<h2>Data Source</h2>', '<p>The orangeJuice dataset from the bayesm R package. Montgomery, A. L. (1997), &ldquo;Creating Micro-Marketing Pricing Strategies Using Supermarket Scanner Data,&rdquo; <em>Marketing Science</em>, 16(4), 315-337. Dominick&rsquo;s data is provided by the Kilts Center for Marketing at the University of Chicago Booth School of Business.</p>', '</main>', '</body>', '</html>')
stopifnot(length(row) == 11, length(cells) == 11)
writeLines(enc2utf8(page), "index.html", useBytes = TRUE)

# The cover image, 1,600 by 480, the same shape as the other project covers
bars <- data.frame(who = factor(c("Store pays it all", "Supplier pays half", "Supplier pays it all"), c("Supplier pays it all", "Supplier pays half", "Store pays it all")), share = pays)
cover <- ggplot(bars, aes(share, who)) + geom_col(aes(fill = share == max(share)), width = .62) + geom_text(aes(label = pct(share)), hjust = -.18, size = 8.2, fontface = "bold", colour = "#191919") +
  scale_fill_manual(values = c("#a9adb3", "#257de0"), guide = "none") + scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + labs(title = "Which Promotions Pay Off?", subtitle = sprintf("Share of %s orange juice promotions expected to raise category profit", nrow(promos)), caption = "Model estimates for 83 supermarkets, 1990 to 1992. Data: orangeJuice, bayesm R package.", x = NULL, y = NULL) +
  theme_minimal(base_size = 20) + theme(panel.grid = element_blank(), axis.text.x = element_blank(), axis.text.y = element_text(size = 19, colour = "#191919", hjust = 0, margin = margin(r = 14)), plot.title = element_text(size = 29, face = "bold", colour = "#191919"), plot.subtitle = element_text(size = 18, colour = "#555555", margin = margin(b = 8)), plot.caption = element_text(size = 13.5, colour = "#666666", hjust = 0, margin = margin(t = 6)),
    plot.title.position = "plot", plot.caption.position = "plot", plot.margin = margin(14, 24, 10, 30), plot.background = element_rect(fill = "white", colour = NA))
ggsave("report/portfolio_cover.png", cover, width = 16, height = 4.8, dpi = 100)
cat("Wrote index.html and report/portfolio_cover.png\n")
