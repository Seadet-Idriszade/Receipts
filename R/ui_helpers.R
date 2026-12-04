# ==============================================================================
#  ui_helpers.R  —  Qrafik və kart komponentləri
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny); library(bslib); library(plotly); library(DT)
})

vlab <- function(x, y, lab, col = "#55697F", yshift = 24) {
  k <- which(is.finite(y))
  lapply(k, function(i) list(x = x[i], y = y[i], text = lab[i],
                             textangle = -90, showarrow = FALSE, yshift = yshift,
                             xanchor = "center", yanchor = "bottom",
                             font = list(color = col, size = 9)))
}

tema <- function(p, legend = TRUE, xt = "", yt = "") {
  ax <- function(t) list(
    title = list(text = t, font = list(size = 12, color = "#55697F")),
    gridcolor = "#EDF1F6", zerolinecolor = "#D9E2EC", linecolor = "#D9E2EC",
    tickfont = list(color = "#55697F", size = 11), automargin = TRUE)
  
  p |>
    layout(
      font = list(family = "Segoe UI, Inter, sans-serif", color = "#16293F", size = 12),
      margin = list(t = 14, r = 18, l = 10, b = 46),
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
      hoverlabel = list(bgcolor = "#FFFFFF", bordercolor = "#C9D6E4",
                        font = list(color = "#16293F", size = 12)),
      showlegend = legend,
      legend = list(orientation = "h", y = -0.2, x = 0,
                    font = list(color = "#55697F", size = 11),
                    bgcolor = "rgba(0,0,0,0)"),
      xaxis = ax(xt), yaxis = ax(yt)) |>
    config(displaylogo = FALSE, displayModeBar = FALSE)
}

h_bar <- function(l, v, col = PAL$primary, xt = "Gəlir (AZN)", lab = NULL, yt = "") {
  o <- order(v); v <- v[o]
  l <- make.unique(qisalt(as.character(l))[o], sep = " ")
  lab <- if (is.null(lab)) fmt_qisa(v) else lab[o]
  if (length(col) > 1) col <- col[o]
  plot_ly(y = factor(l, l), x = v, type = "bar", orientation = "h",
          marker = list(color = col), text = lab,
          textposition = "outside", cliponaxis = FALSE,
          textfont = list(color = "#55697F", size = 11),
          hovertemplate = "%{y}<br>%{x:,.2~f}<extra></extra>") |>
    layout(xaxis = list(range = c(0, max(v, na.rm = TRUE) * 1.28))) |>
    tema(legend = FALSE, xt = xt, yt = yt)
}

v_bar <- function(l, v, col = PAL$primary, xt = "", yt = "", lab = NULL) {
  lab <- if (is.null(lab)) fmt_qisa(v) else lab
  plot_ly(x = factor(l, unique(l)), y = v, type = "bar",
          marker = list(color = col), text = lab,
          textposition = "outside", cliponaxis = FALSE,
          textfont = list(color = "#55697F", size = 11),
          hovertemplate = "%{x}<br>%{y:,.2~f}<extra></extra>") |>
    layout(yaxis = list(range = c(0, max(v, na.rm = TRUE) * 1.22))) |>
    tema(legend = FALSE, xt = xt, yt = yt)
}

v_line <- function(x, y, col = PAL$primary, xt = "Tarix", yt = "",
                   fill = FALSE, lab = FALSE) {
  ymax <- max(y, na.rm = TRUE)
  p <- plot_ly(x = x, y = y, type = "scatter", mode = "lines+markers",
               line = list(color = col, width = 2.5),
               marker = list(color = col, size = 5), connectgaps = FALSE,
               fill = if (fill) "tozeroy" else "none",
               fillcolor = "rgba(31,111,184,.10)",
               hovertemplate = "%{x|%d.%m}<br>%{y:,.2~f}<extra></extra>")
  if (isTRUE(lab))
    p <- p |> layout(annotations = vlab(x, y, fmt_qisa(y), col = PAL$slate),
                     yaxis = list(rangemode = "tozero", range = c(0, ymax * 1.30)))
  else
    p <- p |> layout(yaxis = list(rangemode = "tozero"))
  p |> tema(legend = FALSE, xt = xt, yt = yt)
}

donut <- function(l, v, cols = PAL_SERIES) {
  plot_ly(labels = l, values = v, type = "pie", hole = .6,
          marker = list(colors = cols[seq_along(l)],
                        line = list(color = "#FFFFFF", width = 2)),
          textinfo = "percent", textposition = "inside",
          insidetextfont = list(color = "#FFFFFF", size = 12), sort = TRUE,
          hovertemplate = "%{label}<br>%{value:,.2~f} (%{percent})<extra></extra>") |>
    layout(legend = list(orientation = "v", x = 1.0, y = .5,
                         font = list(color = "#55697F", size = 11))) |>
    tema(legend = TRUE)
}

heat <- function(x, y, z, xt = "", yt = "", unit = "%") {
  plot_ly(x = x, y = y, z = z, type = "heatmap",
          colorscale = list(c(0, "#F2F6FA"), c(0.5, "#86B9E3"), c(1, "#1F6FB8")),
          hovertemplate = paste0("%{y}<br>%{x}: %{z:.1f}", unit, "<extra></extra>"),
          colorbar = list(tickfont = list(color = "#55697F", size = 10),
                          outlinewidth = 0, len = .9)) |>
    tema(legend = FALSE, xt = xt, yt = yt)
}

kart <- function(baslik, ..., h = TRUE)
  card(card_header(baslik), card_body(...), full_screen = h)

kpi <- function(etiket, deyer, alt = NULL, rng = c("", "t", "a", "r", "p")) {
  rng <- match.arg(rng)
  div(class = trimws(paste("kpi", rng)),
      div(class = "l", etiket), div(class = "v", deyer),
      if (!is.null(alt)) div(class = "s", alt))
}

sec <- function(x) div(class = "sec", x)

tbl <- function(x, n = 8, nm = NULL) {
  x <- as.data.frame(x)
  if (!is.null(nm)) names(x) <- nm
  datatable(x, rownames = FALSE, escape = FALSE,
            options = list(pageLength = n, scrollX = TRUE, dom = "tp",
                           language = list(info = "_START_–_END_ / _TOTAL_",
                                           infoEmpty = "0", zeroRecords = "Qeyd yoxdur",
                                           emptyTable = "Qeyd yoxdur",
                                           paginate = list(previous = "‹", `next` = "›"))))
}

chip <- function(ciddilik, mətn, reqem = NULL) {
  cls <- c("kritik" = "kritik", "yüksək" = "yuksek", "orta" = "orta",
           "aşağı" = "asagi", "məlumat" = "")[ciddilik]
  div(class = trimws(paste("alert-chip", cls)),
      span(tags$b(mətn)),
      if (!is.null(reqem) && !is.na(reqem)) span(class = "n", reqem))
}

seri_etiketli <- function(x, y, col = PAL$primary, yt = "", xt = "Tarix",
                          fill = TRUE, vurgu = NULL, lab = NULL) {
  lab <- if (is.null(lab)) fmt_qisa(y) else lab
  mc  <- if (is.null(vurgu)) col else ifelse(vurgu, PAL$red, col)
  ymax <- max(y, na.rm = TRUE)
  plot_ly(x = x, y = y, type = "scatter", mode = "lines+markers",
          line = list(color = col, width = 2.2),
          marker = list(color = mc, size = 7), connectgaps = TRUE,
          fill = if (fill) "tozeroy" else "none",
          fillcolor = "rgba(31,111,184,.08)",
          hovertemplate = "%{x|%d.%m}<br>%{y:,.2~f}<extra></extra>") |>
    layout(annotations = vlab(x, y, lab),
           yaxis = list(rangemode = "tozero", range = c(0, ymax * 1.30))) |>
    tema(legend = FALSE, xt = xt, yt = yt)
}

sutun_etiketli <- function(x, y, col = PAL$ink2, yt = "", xt = "Tarix", vurgu = NULL) {
  mc <- if (is.null(vurgu)) col else ifelse(vurgu, PAL$red, col)
  plot_ly(x = x, y = y, type = "bar", marker = list(color = mc),
          text = fmt_n(y), textposition = "outside", cliponaxis = FALSE,
          textfont = list(color = PAL$slate, size = 9),
          hovertemplate = "%{x|%d.%m}<br>%{y:,.2~f}<extra></extra>") |>
    layout(yaxis = list(range = c(0, max(y, na.rm = TRUE) * 1.2))) |>
    tema(legend = FALSE, xt = xt, yt = yt)
}

sutun_xett <- function(l, sutun, xett, ad_sutun = "Satış həcmi (%)",
                       ad_xett = "Gəlir payı (%)", yt = "Faiz (%)", xt = "") {
  plot_ly() |>
    add_bars(x = l, y = sutun, name = ad_sutun,
             marker = list(color = "#D7DEE7"),
             text = sprintf("%.1f%%", sutun), textposition = "outside",
             textfont = list(color = PAL$ink, size = 12),
             hovertemplate = "%{x}<br>%{y:.1f}%<extra></extra>") |>
    add_trace(x = l, y = xett, type = "scatter", mode = "lines+markers+text",
              name = ad_xett, line = list(color = PAL$red, width = 3),
              marker = list(color = PAL$red, size = 9),
              text = sprintf("%.1f%%", xett), textposition = "top center",
              textfont = list(color = PAL$red, size = 12),
              hovertemplate = "%{x}<br>%{y:.1f}%<extra></extra>") |>
    layout(yaxis = list(range = c(0, max(c(sutun, xett), na.rm = TRUE) * 1.25))) |>
    tema(legend = TRUE, xt = xt, yt = yt)
}

h_bar_qrup <- function(l, v, qrup, xt = "Gəlir (AZN)", lab = NULL) {
  o <- order(v); v <- v[o]; qrup <- qrup[o]
  l <- make.unique(qisalt(as.character(l))[o], sep = " ")
  lab <- if (is.null(lab)) fmt_qisa(v) else lab[o]
  d <- data.frame(l = factor(l, l), v = v, q = qrup, lab = lab)
  plot_ly(d, y = ~l, x = ~v, color = ~q, colors = PAL_SERIES,
          type = "bar", orientation = "h", text = ~lab,
          textposition = "outside", cliponaxis = FALSE,
          textfont = list(color = PAL$slate, size = 11),
          hovertemplate = "%{y}<br>%{x:,.2~f}<extra></extra>") |>
    layout(xaxis = list(range = c(0, max(v, na.rm = TRUE) * 1.3))) |>
    tema(legend = TRUE, xt = xt, yt = "")
}