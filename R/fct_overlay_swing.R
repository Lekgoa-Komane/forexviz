#' Build the swing point marker series
#'
#' Returns four scatter series: bright and broken swing highs, bright and
#' broken swing lows. Broken means price already closed beyond the swing
#' (invalidated_at is on or before the last candle). The far-future
#' placeholder date therefore counts as "not broken".
#'
#' Prices are written as text in each point's name, so the labels need no
#' JavaScript and the series can be sent to the chart as plain data.
#'
#' @param registry data.table from forexengine (table "registry"), or NULL.
#' @param last_time POSIXct, time of the last candle on the chart.
#' @param decimals Number of decimals for the price labels.
#' @param show_high,show_low FALSE empties the high or the low series.
#' @param candle_times POSIXct vector, the times of the candles on the chart.
#'   Each swing is put on the candle whose bar contains it, and a swing with no
#'   such candle is left out. This matters: the zoom cannot hide a point that
#'   is not on the chart, so its price would stretch the price axis and squash
#'   the candles. NULL means no check.
#' @return A named list of four echarts series.
#' @noRd
build_swing_series <- function(
  registry,
  last_time,
  decimals,
  show_high = TRUE,
  show_low = TRUE,
  candle_times = NULL
) {
  swing_types <- c("swing_high", "swing_low")
  has_rows <- !is.null(registry) && nrow(registry) > 0L
  sw <- if (has_rows) registry[registry$type %in% swing_types, ] else NULL
  has_rows <- !is.null(sw) && nrow(sw) > 0L

  # Put every swing on a candle that is on the chart, drop the rest.
  candle_idx <- NULL
  if (has_rows && !is.null(candle_times)) {
    candle_idx <- swing_candle_index(sw$formed_at, candle_times)
    on_chart <- !is.na(candle_idx)
    sw <- sw[on_chart, ]
    candle_idx <- candle_idx[on_chart]
    has_rows <- nrow(sw) > 0L
  }

  broken <- if (has_rows) {
    !is.na(sw$invalidated_at) & sw$invalidated_at <= last_time
  } else {
    logical(0)
  }
  times <- if (!has_rows) {
    character(0)
  } else if (is.null(candle_idx)) {
    format(sw$formed_at, tz = "UTC", format = "%Y-%m-%d %H:%M:%S")
  } else {
    # the candle's own time text, so it always matches the chart's time axis
    format(candle_times[candle_idx], tz = "UTC", format = "%Y-%m-%d %H:%M:%S")
  }

  points <- function(type, is_broken, show) {
    if (!show || !has_rows) {
      return(list())
    }
    keep <- sw$type == type & broken == is_broken
    prices <- sw$critical_value[keep]
    labels <- formatC(prices, format = "f", digits = decimals)
    unname(Map(
      function(t, p, l) list(name = l, value = list(t, p)),
      times[keep],
      prices,
      labels
    ))
  }

  list(
    swing_high = swing_series(
      "swing_high",
      points("swing_high", FALSE, show_high),
      TRUE,
      FALSE
    ),
    swing_high_broken = swing_series(
      "swing_high_broken",
      points("swing_high", TRUE, show_high),
      TRUE,
      TRUE
    ),
    swing_low = swing_series(
      "swing_low",
      points("swing_low", FALSE, show_low),
      FALSE,
      FALSE
    ),
    swing_low_broken = swing_series(
      "swing_low_broken",
      points("swing_low", TRUE, show_low),
      FALSE,
      TRUE
    )
  )
}

#' Which candle does each time belong to?
#'
#' A time belongs to the last candle that starts at or before it, as long as it
#' is less than one and a half bars later. So a registry time at the start of a
#' bar (old engine), at the close of a daily bar (23:59) or at the Friday close
#' of a weekly bar all land on the right candle. A time before the first candle,
#' or far after the last one, belongs to no candle.
#'
#' @param times POSIXct, the times to place (for example formed_at).
#' @param candle_times POSIXct, the candle times on the chart, oldest first.
#' @return Integer vector, one candle position per time, NA if none.
#' @noRd
swing_candle_index <- function(times, candle_times) {
  ct <- as.numeric(candle_times)
  tt <- as.numeric(times)
  if (length(ct) == 0L) {
    return(rep(NA_integer_, length(tt)))
  }
  idx <- findInterval(tt, ct) # 0 = before the first candle
  idx[idx == 0L] <- NA_integer_
  one_bar <- if (length(ct) >= 2L) stats::median(diff(ct)) else Inf
  too_late <- !is.na(idx) & (tt - ct[pmax(idx, 1L)]) >= 1.5 * one_bar
  idx[too_late] <- NA_integer_
  idx
}

#' One swing series: look and feel for highs or lows, bright or dimmed
#' @noRd
swing_series <- function(name, data, is_high, dim) {
  cols <- chart_colors
  lay <- chart_layout
  opacity <- if (dim) lay$swing_dim else 1

  list(
    name = name,
    type = "scatter",
    symbol = "triangle",
    symbolRotate = if (is_high) 180 else 0, # high points down
    symbolSize = lay$swing_size,
    symbolOffset = c(0, if (is_high) -lay$swing_gap else lay$swing_gap),
    z = 10,
    animation = FALSE,
    itemStyle = list(
      color = if (is_high) cols$swing_high else cols$swing_low,
      opacity = opacity
    ),
    label = list(
      show = TRUE,
      position = if (is_high) "top" else "bottom",
      formatter = "{b}",
      color = if (dim) {
        sprintf("rgba(255,255,255,%s)", opacity)
      } else {
        cols$swing_label
      },
      fontSize = 12,
      fontWeight = "bold"
    ),
    labelLayout = list(hideOverlap = TRUE),
    data = data
  )
}

#' Browser script: show the price labels only when few candles are visible
#'
#' Runs once after the chart is drawn and again at every zoom. Triangles
#' always stay; only the labels switch on and off.
#'
#' @param limit Largest number of visible candles that still shows labels.
#' @return A character string with a JavaScript function(el, x).
#' @noRd
label_toggle_js <- function(limit = chart_layout$label_max_candles) {
  js <- r"---(
function(el, x) {
  var chart = echarts.getInstanceByDom(el);
  if (!chart) { return; }
  el.forexvizOverlay = null;
  var limit = __LIMIT__;
  var last = null;
  function update() {
    var opt = chart.getOption();
    if (!opt.dataZoom || !opt.xAxis || !opt.xAxis[0].data) { return; }
    var dz = opt.dataZoom[0];
    var visible = (dz.end - dz.start) / 100 * opt.xAxis[0].data.length;
    var show = visible <= limit;
    if (show === last) { return; }
    last = show;
    var changes = [];
    (opt.series || []).forEach(function(s) {
      if (s.type === 'scatter' && String(s.name).indexOf('swing_') === 0) {
        changes.push({ name: s.name, label: { show: show } });
      } else if (s.type === 'line' && s.markLine) {
        changes.push({ name: s.name, markLine: { label: { show: show } } });
      }
    });
    if (changes.length) { chart.setOption({ series: changes }); }
  }
  el.forexvizUpdateLabels = function(force) {
    if (force) { last = null; }
    update();
  };
  chart.on('datazoom', update);
  chart.on('restore', function() {
    if (el.forexvizOverlay) { chart.setOption({ series: el.forexvizOverlay }); }
    last = null;
    update();
  });
  update();
}
)---"
  gsub("__LIMIT__", format(limit, scientific = FALSE), js, fixed = TRUE)
}
