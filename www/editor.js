// Data View: double-clicking a value-labelled cell opens a dropdown of its
// codes, as in SPSS. Other cells keep DT's own text editor.
(function () {
  var config = {};

  Shiny.addCustomMessageHandler('celestialValueLabels', function (msg) {
    config[msg.id] = msg;
  });

  // Capture phase: runs before DT's delegated dblclick handler.
  document.addEventListener('dblclick', function (e) {
    var td = e.target.closest && e.target.closest('tbody td');
    if (!td) return;
    var box = td.closest('[id$="data_view_tbl"]');
    var cfg = box && config[box.id];
    if (!cfg) return;

    var table = $(td).closest('table').DataTable();
    var col = table.cell(td).index().column;   // 0 is the row-number column
    var options = cfg.columns[col];
    if (!options) return;

    e.stopPropagation();
    e.preventDefault();
    if (td.querySelector('select')) return;

    var row = parseInt(table.row(td.parentNode).data()[0], 10);
    var shown = td.textContent;
    var select = document.createElement('select');
    select.className = 'form-control input-sm';
    select.setAttribute('aria-label', 'Value');

    var current = options.filter(function (o) { return o.value === shown || o.name === shown; })[0];
    select.add(new Option('(missing)', ''));
    options.forEach(function (o) { select.add(new Option(o.value + ' = ' + o.name, o.value)); });
    // keep an unlabelled code selectable so opening the list changes nothing
    if (!current && shown !== '') select.add(new Option(shown, shown));
    select.value = current ? current.value : shown;

    var done = false;
    select.addEventListener('change', function () {
      done = true;
      var value = select.value;
      td.textContent = value;
      Shiny.setInputValue(cfg.input, { row: row, col: col, value: value }, { priority: 'event' });
    });
    select.addEventListener('blur', function () {
      if (!done) td.textContent = shown;
    });
    select.addEventListener('keydown', function (k) {
      if (k.key === 'Escape') select.blur();
    });

    td.textContent = '';
    td.appendChild(select);
    select.focus();
  }, true);
})();
