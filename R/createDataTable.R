createDataTable <- function(stats, plot_ready, search = NULL, search_cols = NULL) {
  DT::renderDataTable({
    # check if data is already prepared and if not show dummy table
    if (plot_ready == "FALSE") {
      #dummy data
      placeholder <- cbind(
        tibble(" " = rep("", 10)),
        tibble(mz = c("load", rep("", 9)),
               mzIdx = c("data", rep("", 9)),
               pEC50 = c("to display", rep("", 9)),
               R2 = c("peak", rep("", 9)),
               log2FC = c("table", rep("", 9)))
      )
      return(DT::datatable(placeholder, rownames = FALSE,
                           options = mzTableOptions(placeholder)))
    }

    data <- cbind(tibble(" " = rep("", nrow(stats))), displayStats(stats))
    DT::datatable(data, filter = "bottom", rownames = FALSE,
                  options = mzTableOptions(data, stats, search = search,
                                             search_cols = search_cols),
                  selection = "none")
  },
  server = FALSE
  )
}

# options of the peak table; the interval columns are shown inside the pEC50
# cell, so they are hidden and only read by the render function. The value stays
# the sort key and the filter.
mzTableOptions <- function(data, stats = NULL, search = NULL, search_cols = NULL) {
  # DT counts the columns from 0, and the table starts with the checkbox column
  valueColumn <- match("pEC50", names(data)) - 1L
  hasInterval <- !is.na(valueColumn) && valueColumn >= 0L &&
    all(c("pEC50_low", "pEC50_high") %in% names(data))

  # the model is the one property of a curve the user can change per feature: the
  # other one is fitted from the intensities that are in the result, so this is a
  # choice, not a new run. A feature without a drc curve has nothing to choose.
  fitColumn <- match("fit", names(data)) - 1L
  choosable <- if (!is.na(fitColumn) && !is.null(stats) &&
                   "fit" %in% names(stats)) {
    !is.na(stats$fit) & stats$fit %in% c("4PL", "5PL")
  } else {
    rep(FALSE, nrow(data))
  }

  columnDefs <- list(
    list(
      targets = 0,
      orderable = TRUE,
      searchable = FALSE,
      className = "dt-center m2ara-check-col",
      width = "20px",
      render = DT::JS(
        "function(data, type, row) {
           var sel = window.m2araSelected || [];
           var idx = parseInt(row[2], 10);
           // sorting puts the selected features first
           if (type === 'sort') { return sel.indexOf(idx) >= 0 ? '0' : '1'; }
           if (type !== 'display') { return data; }
           var checked = sel.indexOf(idx) >= 0;
           var full = sel.length >= 4;
           var dis = (!checked && full) ? ' disabled' : '';
           var chk = checked ? ' checked' : '';
           return '<input type=\"checkbox\" class=\"m2ara-check\" value=\"' +
                  idx + '\"' + chk + dis + ' />';
         }"
      )
    )
  )
  if (hasInterval) {
    columnDefs <- c(columnDefs, list(
      list(targets = valueColumn + 1L, visible = FALSE),
      list(targets = valueColumn + 2L, visible = FALSE),
      list(
        targets = valueColumn,
        render = DT::JS(sprintf(
          "function(data, type, row) {
             if (type !== 'display') { return data; }
             var low = row[%d];
             var high = row[%d];
             var value = (data === null || data === '') ? 'NA' : data;
             if (low === null || high === null) { return value; }
             return value + ' [' + low + ' \\u2013 ' + high + ']';
           }", valueColumn + 1L, valueColumn + 2L))
      )
    ))
  }

  # the model of a feature as a choice: every family that was fitted is kept with
  # the result, so the list can show what each of them weighs (AIC) and switching
  # is a click, not a fit
  if (!is.na(fitColumn) && fitColumn >= 0L) {
    aicColumns <- vapply(c("AIC_4PL", "AIC_5PL", "AIC_BC"),
                         function(name) match(name, names(data)) - 1L, integer(1))
    if (all(!choosable)) {
      # nothing to choose (another engine, or no curve anywhere): plain text
      columnDefs <- c(columnDefs, list(list(targets = fitColumn, orderable = TRUE)))
    } else {
      # the numbers are part of the labels, the columns themselves stay hidden
      indexOf <- function(name) {
        value <- aicColumns[[name]]
        if (is.na(value)) "null" else as.character(value)
      }

      modelRenderer <- DT::JS(sprintf(
        "function(data, type, row) {
           if (type !== 'display') { return data; }
           var model = (data === null) ? '' : String(data);
           var known = ['4PL', '5PL', 'BC'];
           if (known.indexOf(model) < 0) { return model; }
           var idx = parseInt(row[2], 10);
           var aic = { '4PL': row[%s], '5PL': row[%s], 'BC': row[%s] };
           var fmt = function(value) {
             return (value === null || value === undefined || value === '') ?
               '' : ' (AIC: ' + value + ')';
           };
           var html = '';
           known.forEach(function(family) {
             var value = aic[family];
             var label = family + fmt(value);
             html += '<option value=\"' + family + '\"' +
                     (family === model ? ' selected' : '') +
                     (value === null || value === undefined ? ' disabled' : '') +
                     '>' + label + '</option>';
           });
           return '<select class=\"m2ara-model\" data-idx=\"' + idx +
                  '\" data-original=\"' + model + '\">' + html + '</select>';
         }",
        indexOf("AIC_4PL"), indexOf("AIC_5PL"), indexOf("AIC_BC")))

      columnDefs <- c(columnDefs,
                      list(list(targets = fitColumn, orderable = FALSE,
                                render = modelRenderer)))
      for (column in aicColumns[!is.na(aicColumns)]) {
        columnDefs <- c(columnDefs, list(list(targets = column, visible = FALSE)))
      }
    }
  }

  options <- list(
    searching = TRUE,
    lengthChange = FALSE,
    paging = TRUE,
    pageLength = 20,
    autoWidth = FALSE,
    # column 0 is the checkbox for the feature comparison; the state lives in
    # the browser (window.m2araSelected, keyed by mzIdx), so paging/filtering
    # re-applies it without a server round trip
    columnDefs = columnDefs,
    # tint the rows (feature colour when comparing, neutral for a single one)
    rowCallback = DT::JS(
      "function(row, data) {
         var sel = window.m2araSelected || [];
         var pos = sel.indexOf(parseInt(data[2], 10));
         var colours = ['#D55E00', '#009E73', '#CC79A7', '#0072B2'];
         if (pos >= 0 && sel.length === 1) {
           row.style.backgroundColor = 'rgba(0, 0, 0, 0.06)';
           row.style.borderLeft = '4px solid #999999';
         } else if (pos >= 0) {
           var hex = colours[pos];
           var r = parseInt(hex.substr(1, 2), 16);
           var g = parseInt(hex.substr(3, 2), 16);
           var b = parseInt(hex.substr(5, 2), 16);
           row.style.backgroundColor = 'rgba(' + r + ',' + g + ',' + b + ',0.18)';
           row.style.borderLeft = '4px solid ' + hex;
         } else {
           row.style.backgroundColor = '';
           row.style.borderLeft = '';
         }
       }"
    ),
    # after every draw (paging, sorting, filtering, re-render) restore the
    # checkboxes from the browser state and keep the server in sync
    drawCallback = DT::JS(
      "function(settings) {
         if (window.m2araUpdateCheckboxes) { window.m2araUpdateCheckboxes(); }
         if (window.Shiny) {
           Shiny.setInputValue('mzTable_selected',
                               (window.m2araSelected || []).slice(),
                               {priority: 'event'});
         }
       }"
    )
  )

  # the search field survives a redraw: the table is rebuilt when a curve is
  # fitted again, and a filter the user typed should still be in place afterwards
  if (!is.null(search) && length(search) == 1L && !is.na(search) && nzchar(search)) {
    options$search <- list(search = search)
  }
  # the table filters per column (filter = "bottom"), so the column searches are
  # what has to come back - one entry per column, NULL where nothing was typed
  if (!is.null(search_cols) && length(search_cols) == ncol(data)) {
    options$searchCols <- lapply(search_cols, function(value) {
      if (is.null(value) || length(value) == 0L || is.na(value) || !nzchar(value)) {
        NULL
      } else {
        list(search = as.character(value))
      }
    })
  }

  options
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








