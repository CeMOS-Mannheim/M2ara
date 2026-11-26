// M2ara UI behaviour: feature selection, keyboard shortcuts, share links.
//
// The state of the feature comparison lives here (keyed by mzIdx), so ticking a
// checkbox never re-renders the table and the selection survives paging,
// filtering and sorting.
//
// The script is loaded in the page head, i.e. before Shiny and jQuery are
// guaranteed to exist, so everything that needs them is registered in
// m2araInit().

window.m2araSelected = window.m2araSelected || [];
window.m2araColours = window.m2araColours || ['#D55E00', '#009E73', '#CC79A7', '#0072B2'];

// restore checkboxes, disabled state and row colours from the state
window.m2araUpdateCheckboxes = function () {
  var sel = window.m2araSelected || [];
  var full = sel.length >= 4;

  jQuery('#mzTable input.m2ara-check').each(function () {
    var idx = parseInt(this.value, 10);
    var checked = sel.indexOf(idx) >= 0;
    this.checked = checked;
    this.disabled = (!checked && full);
  });

  jQuery('#mzTable tbody tr').each(function () {
    var boxes = jQuery(this).find('input.m2ara-check');
    if (boxes.length === 0) { return; }
    var pos = sel.indexOf(parseInt(boxes.val(), 10));
    if (pos >= 0 && sel.length === 1) {
      this.style.backgroundColor = 'rgba(0, 0, 0, 0.06)';
      this.style.borderLeft = '4px solid #999999';
    } else if (pos >= 0) {
      var hex = window.m2araColours[pos];
      var r = parseInt(hex.substr(1, 2), 16);
      var g = parseInt(hex.substr(3, 2), 16);
      var b = parseInt(hex.substr(5, 2), 16);
      this.style.backgroundColor = 'rgba(' + r + ',' + g + ',' + b + ',0.18)';
      this.style.borderLeft = '4px solid ' + hex;
    } else {
      this.style.backgroundColor = '';
      this.style.borderLeft = '';
    }
  });
};

function m2araSendSelection() {
  Shiny.setInputValue('mzTable_selected', (window.m2araSelected || []).slice(),
                      {priority: 'event'});
}

function m2araRedrawTable() {
  var table = jQuery('#mzTable table').DataTable();
  if (table && table.rows) { table.rows().invalidate('data').draw(false); }
}

function m2araClick(id) {
  var el = document.getElementById(id);
  if (el && !el.disabled) { el.click(); }
}

function m2araFocusSearch() {
  var box = jQuery('#mzTable .dataTables_filter input').first();
  if (box.length === 0) { box = jQuery('#mzTable input[type=search]').first(); }
  box.focus();
  if (box.select) { box.select(); }
}

// keyboard shortcuts ---------------------------------------------------------
function m2araKeydown(e) {
  var key = (e.key || '').toLowerCase();
  var ctrl = e.ctrlKey || e.metaKey;
  var target = e.target || {};
  var typing = /^(input|textarea|select)$/i.test(target.tagName) || target.isContentEditable;

  if (ctrl && e.key === 'Enter') {
    e.preventDefault();
    m2araClick('process');
    return;
  }
  if (ctrl && !e.shiftKey && key === 'f') {
    e.preventDefault();
    m2araFocusSearch();
    return;
  }
  if (ctrl && !e.shiftKey && key === 's') {
    e.preventDefault();
    m2araClick('downloadPlot');
    return;
  }
  if (ctrl && !e.shiftKey && key === 'e') {
    e.preventDefault();
    m2araClick('exportRun');
    return;
  }
  if (ctrl && !e.shiftKey && key === 'd') {
    e.preventDefault();
    m2araClick('clearSelection');
    return;
  }
  if (ctrl && e.shiftKey && /^[1-4]$/.test(key)) {
    e.preventDefault();
    var row = jQuery('#mzTable tbody tr:eq(' + (parseInt(key, 10) - 1) + ')');
    var box = row.find('input.m2ara-check');
    if (box.length > 0 && !box.prop('disabled')) { box.trigger('click'); }
    return;
  }
  if (ctrl && key === '/') {
    e.preventDefault();
    jQuery('#m2araShortcuts').toggle();
    return;
  }
  if (key === 'escape' && !typing) {
    m2araClick('clearSelection');
  }
}

// registration ---------------------------------------------------------------
function m2araInit() {
  if (!window.jQuery || !window.Shiny) {
    window.setTimeout(m2araInit, 50);
    return;
  }

  jQuery(document).on('change', '#mzTable input.m2ara-check', function () {
    var idx = parseInt(this.value, 10);
    var sel = window.m2araSelected || [];
    if (this.checked) {
      if (sel.length >= 4) { this.checked = false; return; }
      if (sel.indexOf(idx) < 0) { sel.push(idx); }
    } else {
      sel = sel.filter(function (v) { return v !== idx; });
    }
    window.m2araSelected = sel;
    window.m2araUpdateCheckboxes();
    m2araSendSelection();
    m2araRedrawTable();
  });

  // a click on a row selects exactly that feature (the behaviour before the
  // comparison existed); the checkboxes are needed only for several features
  jQuery(document).on('click', '#mzTable tbody tr', function (e) {
    // a click into a control of the row is not a click on the row: opening the
    // model dropdown must not select the feature and redraw the table, that would
    // close the dropdown again
    if (jQuery(e.target).closest('input, select, option, a, button').length) { return; }
    var sel = window.m2araSelected || [];
    if (sel.length > 1) { return; }  // keep an explicit comparison

    var box = jQuery(this).find('input.m2ara-check');
    if (box.length === 0 || box.prop('disabled')) { return; }

    window.m2araSelected = [parseInt(box.val(), 10)];
    window.m2araUpdateCheckboxes();
    m2araSendSelection();
    m2araRedrawTable();
  });

  // server side control of the selection
  Shiny.addCustomMessageHandler('m2ara_reset_selection', function (msg) {
    window.m2araSelected = [];
    window.m2araUpdateCheckboxes();
    m2araSendSelection();
    // a new result starts with the full table: the search, the column filters and
    // the page the table remembers belong to the result that is gone now.
    // DataTables lives on the <table> inside the output div, and only there - an
    // initialisation on the div itself would raise "Non-table node".
    try {
      var node = document.querySelector('#mzTable table');
      if (node && window.jQuery && jQuery.fn.dataTable &&
          jQuery.fn.dataTable.isDataTable(node)) {
        jQuery(node).DataTable().state.clear();
      }
    } catch (e) { /* the table may not exist yet */ }
    m2araRedrawTable();
  });

  Shiny.addCustomMessageHandler('m2ara_set_selection', function (msg) {
    window.m2araSelected = (msg || []).map(function (v) { return parseInt(v, 10); });
    window.m2araUpdateCheckboxes();
    m2araSendSelection();
    m2araRedrawTable();
  });

  // show the share link; copying happens in the click handler because the
  // clipboard API refuses writes that are not triggered by a user gesture
  Shiny.addCustomMessageHandler('m2ara_show_link', function (msg) {
    var box = document.getElementById('m2araLinkBox');
    var input = document.getElementById('m2araLinkInput');
    if (!box || !input) { return; }
    input.value = msg.url;
    box.style.display = 'block';
    var local = document.getElementById('m2araLinkLocal');
    if (local) { local.style.display = msg.local ? 'block' : 'none'; }
    input.focus();
    input.select();
  });

  jQuery(document).on('click', '#m2araLinkCopy', function () {
    var input = document.getElementById('m2araLinkInput');
    if (!input) { return; }
    var url = input.value;
    var done = function () {
      jQuery('#m2araLinkHint').text('Link copied to the clipboard.');
    };
    if (navigator.clipboard && navigator.clipboard.writeText) {
      navigator.clipboard.writeText(url).then(done, function () {
        input.focus(); input.select(); document.execCommand('copy'); done();
      });
    } else {
      input.focus(); input.select(); document.execCommand('copy'); done();
    }
  });

  jQuery(document).on('click', '#m2araLinkClose', function () {
    jQuery('#m2araLinkBox').hide();
  });

  // open a shared view inside this installation: only the state matters, so a
  // link from another computer (different host/port) still works
  jQuery(document).on('click', '#m2araOpenButton', function () {
    var input = document.getElementById('m2araOpenInput');
    if (!input) { return; }
    var text = (input.value || '').trim();
    if (!text) { return; }

    var state = text;
    var match = /[?&]state=([^&]+)/.exec(text);
    if (match) { state = decodeURIComponent(match[1]); }
    state = state.replace(/[?#].*$/, '');

    var base = window.location.pathname || '';
    window.location.href = base + '?state=' + encodeURIComponent(state);
  });

  jQuery(document).on('keydown', m2araKeydown);
}

m2araInit();

// Progress of a running process ------------------------------------------------
//
// The bar is fed by a custom message from the server, not by an output: a run
// blocks the server, and outputs are only sent when it is over - a message goes
// out over the websocket immediately.
Shiny.addCustomMessageHandler('m2ara_progress', function (msg) {
  var box = document.getElementById('m2ara-progress');
  if (!box) { return; }
  if (msg.done) {
    box.style.display = 'none';
    return;
  }
  box.style.display = 'block';
  var bar = box.querySelector('.m2ara-progress-bar');
  var label = box.querySelector('.m2ara-progress-label');
  var percent = Math.max(2, Math.round(msg.percent));
  if (bar) { bar.style.width = percent + '%'; bar.textContent = percent + '%'; }
  if (label) { label.textContent = msg.label || ''; }
});
// Model of a feature ------------------------------------------------------------
//
// The table renders the model as a <select> per row. The handler is delegated to
// the document, because the table redraws its cells on paging, sorting and
// filtering - a handler bound to the element itself would be lost with them.
document.addEventListener('change', function (event) {
  var target = event.target;
  if (!target || !target.classList || !target.classList.contains('m2ara-model')) {
    return;
  }
  var idx = parseInt(target.getAttribute('data-idx'), 10);
  if (isNaN(idx) || !window.Shiny) { return; }
  // a click that leaves the value alone must not start a fit: the cell keeps the
  // model it was drawn with, and only another one is worth a round trip
  if (target.value === target.getAttribute('data-original')) { return; }
  Shiny.setInputValue('mzTableModel', { mzIdx: idx, model: target.value },
                      { priority: 'event' });
});