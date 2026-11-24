createDataTable <- function(stats, plot_ready) {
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
                  options = mzTableOptions(data), selection = "none")
  },
  server = FALSE
  )
}

# options of the peak table; the interval columns are shown inside the pEC50
# cell, so they are hidden and only read by the render function. The value stays
# the sort key and the filter.
mzTableOptions <- function(data) {
  # DT counts the columns from 0, and the table starts with the checkbox column
  valueColumn <- match("pEC50", names(data)) - 1L
  hasInterval <- !is.na(valueColumn) && valueColumn >= 0L &&
    all(c("pEC50_low", "pEC50_high") %in% names(data))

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

  list(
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
  # a p value of the lack-of-fit test is small when the model does not describe
  # the feature, so significant digits speak louder than decimals - but three
  # are more than a p value needs
  sigColumn("lackOfFit", 2)
  for (nm in c("TIC", "peak_intensity", "Norm_factor", "intensity")) {
    sigColumn(nm, 3)
  }

  out
}

