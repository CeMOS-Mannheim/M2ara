# The peak table: one row per mass feature.
#
# The table is rebuilt whenever the statistics change - after a run, after a
# single curve was fitted with another model, and after every change of the
# search. That is cheap because a row is only a slice of the statistics; no curve
# is computed here.
#
# The search field belongs to the app and not to the table widget: its value is a
# normal Shiny input, so it survives a rebuild. A search that lives inside the
# widget would be empty again as soon as the table is rendered again.

# the table as it is shown: the checkbox column in front, the rest rounded for
# reading. The rounding happens in displayStats(), the values behind it stay.
resultTableData <- function(stats) {
  if (is.null(stats) || nrow(stats) == 0L) {
    return(data.frame(check = character(0), stringsAsFactors = FALSE))
  }

  cbind(data.frame(check = rep("", nrow(stats)), stringsAsFactors = FALSE),
        displayStats(stats))
}

# The rows the table shows.
#
# `query`   is a plain text search: it looks for the text anywhere in the row, so
#           "306" finds the feature, "5PL" the curves of that family.
# `filter`  are conditions, one per column, separated by commas:
#             R2 > 0.7
#             mz 800-1000          (or mz 800:1000)
#             log2FC > 1
#             fit = 4PL
#           A term that cannot be read is reported, not ignored silently.
filterStats <- function(stats, query, filter = NULL) {
  if (is.null(stats) || nrow(stats) == 0L) {
    return(stats)
  }

  rows <- rep(TRUE, nrow(stats))

  query <- trimws(paste(query, collapse = " "))
  if (nzchar(query)) {
    shown <- displayStats(stats)
    haystack <- apply(shown, 1L, function(row) paste(row, collapse = " "))
    # fixed matching (the text is taken literally, not as a pattern) and case
    # insensitive by lower-casing both sides
    rows <- rows & grepl(tolower(query), tolower(haystack), fixed = TRUE)
  }

  parsed <- parseFilter(filter, names(stats))
  for (condition in parsed$conditions) {
    rows <- rows & applyFilterCondition(stats, condition)
  }

  result <- stats[rows, , drop = FALSE]
  if (length(parsed$unknown) > 0L) {
    attr(result, "unknownFilter") <- parsed$unknown
  }
  result
}

# A filter condition as it was typed:
#
#   list(column = "R2", type = "numeric", op = ">", value = 0.7)
#   list(column = "mz", type = "range", low = 800, high = 1000)
#   list(column = "fit", type = "text", op = "=", value = "4PL")
#
# Unknown columns and unreadable values come back in `unknown` so the app can say
# what it did not understand.
parseFilter <- function(text, columns) {
  text <- trimws(paste(text, collapse = " "))
  if (!nzchar(text) || length(columns) == 0L) {
    return(list(conditions = list(), unknown = character(0)))
  }

  terms <- trimws(strsplit(text, ",", fixed = TRUE)[[1]])
  terms <- terms[nzchar(terms)]

  conditions <- list()
  unknown <- character(0)
  for (term in terms) {
    condition <- parseFilterTerm(term, columns)
    if (is.null(condition)) {
      unknown <- c(unknown, term)
    } else {
      conditions[[length(conditions) + 1L]] <- condition
    }
  }

  list(conditions = conditions, unknown = unknown)
}

parseFilterTerm <- function(term, columns) {
  # the first word is the column, the rest the condition
  split <- regexpr("\\s", term)
  if (split < 1L) {
    return(NULL)
  }
  column <- substring(term, 1L, split - 1L)
  rest <- trimws(substring(term, split + 1L))
  if (!nzchar(rest)) {
    return(NULL)
  }

  index <- match(tolower(column), tolower(columns))
  if (is.na(index)) {
    return(NULL)
  }
  column <- columns[[index]]

  for (operator in c(">=", "<=", "!=", "==", ">", "<", "=")) {
    if (startsWith(rest, operator)) {
      value <- trimws(substring(rest, nchar(operator) + 1L))
      return(textOrNumberCondition(column, operator, value))
    }
  }

  # a bare "800-1000" is a range
  range <- regmatches(rest, regexec("^(-?[0-9.]+)\\s*[-:]\\s*(-?[0-9.]+)$", rest))[[1]]
  if (length(range) == 3L) {
    low <- suppressWarnings(as.numeric(range[2L]))
    high <- suppressWarnings(as.numeric(range[3L]))
    if (is.finite(low) && is.finite(high)) {
      if (low > high) {
        swapped <- low
        low <- high
        high <- swapped
      }
      return(list(column = column, type = "range", low = low, high = high))
    }
  }

  textOrNumberCondition(column, "=", rest)
}

textOrNumberCondition <- function(column, operator, value) {
  if (!nzchar(value)) {
    return(NULL)
  }
  number <- suppressWarnings(as.numeric(value))
  if (is.finite(number)) {
    return(list(column = column, type = "numeric", op = operator, value = number))
  }
  if (operator %in% c(">", "<", ">=", "<=")) {
    return(NULL)  # text can only be compared for equality
  }
  list(column = column, type = "text", op = operator, value = value)
}

applyFilterCondition <- function(stats, condition) {
  values <- stats[[condition$column]]
  if (is.null(values)) {
    return(rep(FALSE, nrow(stats)))
  }

  if (identical(condition$type, "range")) {
    numbers <- suppressWarnings(as.numeric(values))
    return(!is.na(numbers) & numbers >= condition$low & numbers <= condition$high)
  }

  if (identical(condition$type, "numeric")) {
    numbers <- suppressWarnings(as.numeric(values))
    value <- condition$value
    return(switch(condition$op,
                  ">" = !is.na(numbers) & numbers > value,
                  "<" = !is.na(numbers) & numbers < value,
                  ">=" = !is.na(numbers) & numbers >= value,
                  "<=" = !is.na(numbers) & numbers <= value,
                  "!=" = is.na(numbers) | numbers != value,
                  !is.na(numbers) & numbers == value))
  }

  text <- tolower(as.character(values))
  value <- tolower(condition$value)
  if (identical(condition$op, "!=")) {
    !is.na(text) & text != value
  } else if (identical(condition$op, "=")) {
    !is.na(text) & (text == value | grepl(value, text, fixed = TRUE))
  } else {
    !is.na(text) & grepl(value, text, fixed = TRUE)
  }
}

# the table widget
resultTable <- function(stats, plot_ready = TRUE) {
  if (!isTRUE(plot_ready) && !identical(plot_ready, "TRUE")) {
    return(placeholderTable())
  }

  data <- resultTableData(stats)
  reactable::reactable(
    data,
    sortable = TRUE,
    searchable = FALSE,   # the app brings its own field, see filterStats()
    filterable = FALSE,
    defaultPageSize = 20,
    showPageSizeOptions = FALSE,
    highlight = TRUE,
    compact = TRUE,
    borderless = TRUE,
    rowStyle = rowStyleJS(),
    columns = resultTableColumns(data, stats)
  )
}

# before anything is loaded the table shows where the data will appear
placeholderTable <- function() {
  placeholder <- data.frame(
    check = rep("", 10),
    mz = c("load", rep("", 9)),
    mzIdx = c("data", rep("", 9)),
    pEC50 = c("to display", rep("", 9)),
    R2 = c("peak", rep("", 9)),
    log2FC = c("table", rep("", 9)),
    stringsAsFactors = FALSE
  )

  reactable::reactable(
    placeholder,
    sortable = FALSE,
    searchable = FALSE,
    filterable = FALSE,
    defaultPageSize = 10,
    showPageSizeOptions = FALSE,
    compact = TRUE,
    borderless = TRUE,
    columns = list(check = reactable::colDef(name = "", sortable = FALSE))
  )
}

# the columns of the peak table. The interval of the effect concentration and the
# model choice are drawn inside their cell; the columns behind them stay in the
# data (hidden) and keep being the value that is sorted.
resultTableColumns <- function(data, stats = NULL) {
  columns <- list(
    check = reactable::colDef(
      name = "", html = TRUE, cell = checkCellJS(), sortable = FALSE,
      filterable = FALSE, width = 32, align = "center"
    ),
    mzIdx = reactable::colDef(name = "mzIdx", minWidth = 70)
  )

  # the interval of the effect concentration, if the engine reported one
  if (all(c("pEC50_low", "pEC50_high") %in% names(data))) {
    columns$pEC50 <- reactable::colDef(
      cell = intervalCellJS(), minWidth = 160, align = "left"
    )
    columns$pEC50_low <- reactable::colDef(show = FALSE)
    columns$pEC50_high <- reactable::colDef(show = FALSE)
  }

  # the model is the one property of a curve the user can change per feature: the
  # other one is fitted from the intensities that are in the result, so this is a
  # choice, not a new run. A feature without a drc curve has nothing to choose.
  choosable <- !is.null(stats) && "fit" %in% names(stats) &&
    any(!is.na(stats$fit) & stats$fit %in% c("4PL", "5PL", "BC"))
  if ("fit" %in% names(data) && choosable) {
    columns$fit <- reactable::colDef(
      html = TRUE, cell = modelCellJS(), minWidth = 220, align = "left"
    )
  }
  for (name in c("AIC_4PL", "AIC_5PL", "AIC_BC")) {
    if (name %in% names(data)) {
      columns[[name]] <- reactable::colDef(show = FALSE)
    }
  }

  columns
}

# checkbox of a row. The selection itself lives in the browser
# (window.m2araSelected, keyed by mzIdx), so paging and a new rendering of the
# table keep it without a round trip.
checkCellJS <- function() {
  reactable::JS(
    "function(cellInfo) {
       var idx = cellInfo.row.mzIdx;
       var sel = window.m2araSelected || [];
       var checked = sel.indexOf(idx) >= 0;
       var disabled = (!checked && sel.length >= 4) ? ' disabled' : '';
       return '<input type=\"checkbox\" class=\"m2ara-check\" value=\"' + idx +
              '\"' + (checked ? ' checked' : '') + disabled + ' />';
     }"
  )
}

# value of the effect concentration together with its interval
intervalCellJS <- function() {
  reactable::JS(
    "function(cellInfo) {
       var value = (cellInfo.value === null || cellInfo.value === undefined) ?
         'NA' : String(cellInfo.value);
       var low = cellInfo.row.pEC50_low;
       var high = cellInfo.row.pEC50_high;
       if (low === null || low === undefined ||
           high === null || high === undefined) {
         return value;
       }
       return value + ' [' + low + ' \\u2013 ' + high + ']';
     }"
  )
}

# the model as a choice: every family that was fitted for the feature is kept
# with the result, so the list shows what each of them weighs (AIC) and switching
# is a click, not a fit. Families without a curve are shown but cannot be picked.
modelCellJS <- function() {
  reactable::JS(
    "function(cellInfo) {
       var model = (cellInfo.value === null || cellInfo.value === undefined) ?
         '' : String(cellInfo.value);
       var known = ['4PL', '5PL', 'BC'];
       if (known.indexOf(model) < 0) { return model; }
       var row = cellInfo.row;
       var aic = { '4PL': row.AIC_4PL, '5PL': row.AIC_5PL, 'BC': row.AIC_BC };
       var hasValue = function(value) {
         return !(value === null || value === undefined || value === '');
       };
       var html = '';
       known.forEach(function(family) {
         var value = aic[family];
         var label = family + (hasValue(value) ? ' (AIC: ' + value + ')' : '');
         html += '<option value=\"' + family + '\"' +
                 (family === model ? ' selected' : '') +
                 (hasValue(value) ? '' : ' disabled') +
                 '>' + label + '</option>';
       });
       return '<select class=\"m2ara-model\" data-idx=\"' + row.mzIdx +
              '\" data-original=\"' + model + '\">' + html + '</select>';
     }"
  )
}

# tint a row by its place in the comparison: neutral for a single feature, the
# colour of the curve when several are compared
rowStyleJS <- function() {
  reactable::JS(
    "function(rowInfo) {
       var sel = window.m2araSelected || [];
       var colours = ['#D55E00', '#009E73', '#CC79A7', '#0072B2'];
       var pos = sel.indexOf(rowInfo.row.mzIdx);
       if (pos < 0) { return {}; }
       if (sel.length === 1) {
         return { background: 'rgba(0, 0, 0, 0.06)',
                  borderLeft: '4px solid #999999' };
       }
       var hex = colours[pos % colours.length];
       var r = parseInt(hex.substr(1, 2), 16);
       var g = parseInt(hex.substr(3, 2), 16);
       var b = parseInt(hex.substr(5, 2), 16);
       return { background: 'rgba(' + r + ',' + g + ',' + b + ',0.18)',
                borderLeft: '4px solid ' + hex };
     }"
  )
}

# The table is for reading, not for computing: m/z keeps its decimals, the rest
# is rounded so a column of similar numbers can be compared at a glance. Only the
# displayed copy is rounded, the values behind it stay untouched.
displayStats <- function(stats) {
  out <- as.data.frame(stats)
  if (nrow(out) == 0L) {
    return(out)
  }

  roundColumn <- function(name, digits) {
    if (name %in% names(out) && is.numeric(out[[name]])) {
      out[[name]] <<- round(out[[name]], digits)
    }
  }
  sigColumn <- function(name, digits) {
    if (name %in% names(out) && is.numeric(out[[name]])) {
      out[[name]] <<- signif(out[[name]], digits)
    }
  }

  roundColumn("mz", 4)
  roundColumn("SNR", 1)
  roundColumn("pEC50", 2)
  # the interval of the effect concentration, reported by the drc engine
  roundColumn("pEC50_low", 2)
  roundColumn("pEC50_high", 2)
  roundColumn("R2", 3)
  roundColumn("log2FC", 2)

  for (nm in c("Z'", "V'", "SSMD", "FZ", "FV", "FS", "CRS", "CRS_pEC50")) {
    roundColumn(nm, 2)
  }
  # the share of the total variance that is systematic error, like R2
  roundColumn("systematic_error", 3)
  for (nm in c("TIC", "peak_intensity", "Norm_factor", "intensity")) {
    sigColumn(nm, 3)
  }

  out
}
