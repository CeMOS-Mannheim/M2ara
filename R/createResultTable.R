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
#
# A table without rows keeps its columns: a filter that matches nothing must show
# an empty table, not a table without columns (which a widget cannot draw).
resultTableData <- function(stats) {
  if (is.null(stats)) {
    return(data.frame(check = character(0), stringsAsFactors = FALSE))
  }

  cbind(data.frame(check = rep("", nrow(stats)), stringsAsFactors = FALSE),
        displayStats(stats))
}

# The columns that can be filtered, in the order they appear in the table. The
# filter row above the table has one field per column, so this list is what the UI
# and the server agree on. A column that comes later - the cluster label, for
# example - appears in the filter row with it.
resultFilterColumns <- function(stats = NULL) {
  columns <- c("mz", "mzIdx", "pEC50", "R2", "systematic_error", "log2FC",
               "FS", "FV", "FZ", "CRS", "fit")
  if (is.null(stats)) {
    return(columns)
  }

  # the columns that are drawn inside another cell or hidden behind it are not
  # worth a filter of their own
  hidden <- c("check", "pEC50_low", "pEC50_high", "AIC_4PL", "AIC_5PL",
              "AIC_BC")
  extra <- setdiff(names(stats), c(columns, hidden))

  c(columns[columns %in% names(stats)], extra)
}

# What a field of the filter row shows as an example. The columns are used in
# different ways (a mass is a range, a score a threshold, a model a name), so one
# placeholder does not fit all of them.
filterHint <- function(column) {
  switch(column,
         mz = "800-900",
         mzIdx = "24",
         fit = "4PL",
         cluster = "A",
         "> 0.7")
}

# The rows the table shows.
#
# `query`    is a plain text search over the whole row: "306" finds the feature,
#            "5PL" the curves of that family.
# `filters`  is a list with one entry per column, as typed into the filter row:
#              "306"      rows whose column contains 306      (as in DataTables)
#              "> 0.7"    larger than 0.7
#              "800-1000" between 800 and 1000
#              "4PL"      rows whose column contains 4PL
#            "All", an empty field or a missing entry does not restrict anything.
filterStats <- function(stats, query = NULL, filters = NULL) {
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

  if (length(filters) > 0L) {
    shown <- displayStats(stats)
    for (column in names(filters)) {
      values <- shown[[column]]
      if (is.null(values)) {
        next
      }
      rows <- rows & columnFilterMask(values, stats[[column]], filters[[column]])
    }
  }

  stats[rows, , drop = FALSE]
}

# The mask of one column filter. `shown` are the values as the table shows them
# (what a text search looks at), `raw` the numbers a comparison works with.
columnFilterMask <- function(shown, raw, text) {
  text <- trimws(paste(text, collapse = " "))
  if (!nzchar(text) || tolower(text) == "all") {
    return(rep(TRUE, length(shown)))
  }

  # an operator has to come first, otherwise "-1" would be read as a range
  for (operator in c(">=", "<=", "!=", "==", ">", "<", "=")) {
    if (startsWith(text, operator)) {
      value <- trimws(substring(text, nchar(operator) + 1L))
      if (!nzchar(value)) {
        return(rep(TRUE, length(shown)))
      }
      return(comparisonMask(raw, operator, value))
    }
  }

  # a bare "800-1000" is a range, "800-" means "from 800 on" and "-900"
  # "up to 900" - a filter that is still being typed must not empty the table
  range <- regmatches(text, regexec(
    "^(-?[0-9.]+)?\\s*[-:]\\s*(-?[0-9.]+)?$", text))[[1]]
  if (length(range) == 3L && !nzchar(range[2L]) && !nzchar(range[3L])) {
    # just a "-" or a ":" - nothing to restrict yet
    return(rep(TRUE, length(shown)))
  }
  if (length(range) == 3L) {
    low <- if (nzchar(range[2L])) suppressWarnings(as.numeric(range[2L])) else -Inf
    high <- if (nzchar(range[3L])) suppressWarnings(as.numeric(range[3L])) else Inf
    if (is.finite(low) || is.finite(high)) {
      if (is.finite(low) && is.finite(high) && low > high) {
        swapped <- low
        low <- high
        high <- swapped
      }
      numbers <- suppressWarnings(as.numeric(raw))
      return(!is.na(numbers) & numbers >= low & numbers <= high)
    }
  }

  # plain text: contained in the value, case does not matter - the same as the
  # column filters of the table before
  grepl(tolower(text), tolower(as.character(shown)), fixed = TRUE)
}

comparisonMask <- function(raw, operator, value) {
  number <- suppressWarnings(as.numeric(value))
  if (is.finite(number)) {
    numbers <- suppressWarnings(as.numeric(raw))
    return(switch(operator,
                  ">" = !is.na(numbers) & numbers > number,
                  "<" = !is.na(numbers) & numbers < number,
                  ">=" = !is.na(numbers) & numbers >= number,
                  "<=" = !is.na(numbers) & numbers <= number,
                  "!=" = is.na(numbers) | numbers != number,
                  !is.na(numbers) & numbers == number))
  }

  text <- tolower(as.character(raw))
  value <- tolower(value)
  if (identical(operator, "!=")) {
    !is.na(text) & text != value
  } else if (operator %in% c("=", "==")) {
    !is.na(text) & text == value
  } else {
    # text cannot be ordered
    rep(TRUE, length(text))
  }
}

# the table widget
# The table widget.
#
# `sorted` and `page` are the state the table had before it was built again
# (reactable reports both as inputs). Without them a rebuild - after fitting
# another model for one feature, for example - would drop the order the user was
# reading.
# The table widget.
#
# `sorted` and `page` are the state the table had before it was built again
# (reactable reports both as inputs). Without them a rebuild - after fitting
# another model for one feature, for example - would drop the order the user was
# reading.
resultTable <- function(stats, plot_ready = TRUE, sorted = NULL, page = NULL) {
  if (!isTRUE(plot_ready) && !identical(plot_ready, "TRUE")) {
    return(placeholderTable())
  }

  data <- resultTableData(stats)
  arguments <- list(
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
  if (length(sorted) > 0L) {
    arguments$defaultSorted <- sorted
  }
  # reactable has no defaultPage: the page is set after the table exists, which
  # the app does

  do.call(reactable::reactable, c(list(data), arguments))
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
    mzIdx = if ("mzIdx" %in% names(data)) {
      reactable::colDef(name = "mzIdx", minWidth = 70)
    } else {
      NULL
    }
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
