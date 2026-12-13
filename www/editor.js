// Data View spreadsheet-style keyboard grid editor (plain text + value-label combobox).
// Variable View keeps DT's built-in cell editor untouched.
(function () {
  var config = {};
  var activeEditor = null;
  var pendingFocus = {};
  var comboSeq = 0;

  Shiny.addCustomMessageHandler('celestialValueLabels', function (msg) {
    config[msg.id] = msg;
  });

  function isFormControl(el) {
    if (!el || el.nodeType !== 1) return false;
    var tag = el.tagName;
    if (tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT' || tag === 'BUTTON' || tag === 'A') {
      return true;
    }
    if (el.isContentEditable) return true;
    if (el.closest && el.closest('.selectize-control, .noUi-target')) return true;
    return false;
  }

  function getLabelOptions(cfg, col) {
    if (!cfg || !cfg.columns || Array.isArray(cfg.columns)) return null;
    var opts = cfg.columns[String(col)] || cfg.columns[col];
    return Array.isArray(opts) && opts.length ? opts : null;
  }

  function getDataCell(target) {
    var td = target && target.closest ? target.closest('tbody td') : null;
    if (!td || td.classList.contains('dataTables_empty')) return null;
    var box = td.closest('[id$="data_view_tbl"]');
    var cfg = box && config[box.id];
    if (!cfg) return null;

    var $tbl = $(td).closest('table');
    if (!$tbl.length || !$.fn.DataTable.isDataTable($tbl[0])) return null;
    var table = $tbl.DataTable();
    var idx = table.cell(td).index();
    if (!idx || idx.column === 0) return null; // column 0 is row numbers (not editable)

    var tr = td.parentNode;
    var rowData = table.row(tr).data();
    if (!rowData) return null;
    var origRow = parseInt(rowData[0], 10);
    if (isNaN(origRow)) return null;

    var tbody = td.closest('tbody');
    var pageRow = tbody ? Array.prototype.indexOf.call(tbody.rows, tr) : -1;
    if (pageRow < 0) return null;

    return {
      box: box,
      boxId: box.id,
      cfg: cfg,
      table: table,
      td: td,
      tr: tr,
      col: idx.column,
      origRow: origRow,
      pageRow: pageRow
    };
  }

  function getFocusedDataCell() {
    var ids = Object.keys(config);
    for (var i = 0; i < ids.length; i++) {
      var box = document.getElementById(ids[i]);
      if (!box || box.offsetParent === null) continue;
      var td = box.querySelector('tbody td.focus');
      if (!td) continue;
      var info = getDataCell(td);
      if (info) return info;
    }
    return null;
  }

  function focusCellAt(table, pageRow, col) {
    if (!table || !table.keys) return;
    var rows = table.rows({ page: 'current' }).nodes();
    if (!rows || !rows.length) return;
    var r = pageRow === 'last'
      ? rows.length - 1
      : Math.max(0, Math.min(pageRow, rows.length - 1));
    var tr = rows[r];
    if (!tr) return;
    var cell = table.cell(tr, col);
    if (cell && cell.node()) {
      try {
        table.keys.enable();
        cell.focus();
      } catch (err) {}
    }
  }

  function blurAllGrids() {
    Object.keys(config).forEach(function (id) {
      var box = document.getElementById(id);
      if (!box) return;
      var td = box.querySelector('tbody td.focus');
      if (!td) return;
      try {
        $(td).closest('table').DataTable().cell.blur();
      } catch (err) {}
    });
  }

  // Restore cursor after DT::replaceData or page-turn redraws.
  $(document).on('draw.dt', 'table.dataTable', function () {
    var box = this.closest && this.closest('[id$="data_view_tbl"]');
    if (!box || !config[box.id]) return;
    if (activeEditor && activeEditor.boxId === box.id && !document.body.contains(activeEditor.input)) {
      activeEditor.cancel(false);
    }
    var pending = pendingFocus[box.id];
    if (!pending) return;
    if (Date.now() - pending.ts > 5000) {
      delete pendingFocus[box.id];
      return;
    }

    var table = $(this).DataTable();
    if (pending.pageDelta) {
      var delta = pending.pageDelta;
      var fromPage = pending.fromPage;
      pending.pageDelta = 0;
      pending.ts = Date.now();
      setTimeout(function () {
        var info = table.page.info();
        var nextPage = fromPage + delta;
        if (nextPage >= 0 && nextPage < info.pages) {
          table.page(nextPage).draw('page');
        } else {
          delete pendingFocus[box.id];
          if (!activeEditor && !isFormControl(document.activeElement)) {
            focusCellAt(table, pending.pageRow, pending.col);
          }
        }
      }, 0);
      return;
    }

    delete pendingFocus[box.id];
    setTimeout(function () {
      if (activeEditor || isFormControl(document.activeElement)) return;
      focusCellAt(table, pending.pageRow, pending.col);
    }, 0);
  });

  function openEditor(cellInfo, opts) {
    if (activeEditor) return;

    var td = cellInfo.td;
    var table = cellInfo.table;
    var cfg = cellInfo.cfg;
    var boxId = cellInfo.boxId;
    var col = cellInfo.col;
    var origRow = cellInfo.origRow;
    var pageRow = cellInfo.pageRow;

    var shown = td.textContent;
    var labelOptions = getLabelOptions(cfg, col);
    var isCombo = !!labelOptions;

    var initialCode = shown;
    var currentOptIndex = -1;
    if (isCombo) {
      for (var i = 0; i < labelOptions.length; i++) {
        if (String(labelOptions[i].value) === shown) {
          currentOptIndex = i;
          initialCode = String(labelOptions[i].value);
          break;
        }
      }
      if (currentOptIndex === -1) {
        for (var j = 0; j < labelOptions.length; j++) {
          if (String(labelOptions[j].name) === shown) {
            currentOptIndex = j;
            initialCode = String(labelOptions[j].value);
            break;
          }
        }
      }
    }

    var input = document.createElement('input');
    input.type = 'text';
    input.className = 'form-control input-sm celestial-cell-input';
    input.autocomplete = 'off';
    input.setAttribute('aria-label', 'Edit cell');

    if (opts.mode === 'clear') {
      input.value = '';
    } else if (opts.mode === 'replace') {
      input.value = opts.initialText;
    } else {
      input.value = isCombo ? initialCode : shown;
    }

    if (table.keys) table.keys.disable();

    var finished = false;
    var listbox = null;
    var listboxId = null;
    var filtered = [];
    var activeIdx = -1;
    var missingItem = { value: '', name: '(missing)', display: '(missing)', isMissing: true };
    var allItems = isCombo
      ? [missingItem].concat(labelOptions.map(function (o) {
          return {
            value: String(o.value),
            name: String(o.name),
            display: o.value + ' = ' + o.name,
            isMissing: false
          };
        }))
      : [];

    function computeTarget(dRow, dCol) {
      var pageInfo = table.page.info();
      var rowsOnPage = Math.max(1, pageInfo.end - pageInfo.start);
      var nCols = table.columns().count();

      var targetPageRow = pageRow + dRow;
      var pageDelta = 0;
      if (targetPageRow >= rowsOnPage) {
        if (pageInfo.page + 1 < pageInfo.pages) {
          pageDelta = 1;
          targetPageRow = 0;
        } else {
          targetPageRow = rowsOnPage - 1;
        }
      } else if (targetPageRow < 0) {
        if (pageInfo.page > 0) {
          pageDelta = -1;
          targetPageRow = 'last';
        } else {
          targetPageRow = 0;
        }
      }

      var targetCol = col + dCol;
      if (targetCol < 1) targetCol = 1;
      if (targetCol >= nCols) targetCol = nCols - 1;

      return {
        pageDelta: pageDelta,
        fromPage: pageInfo.page,
        pageRow: targetPageRow,
        col: targetCol
      };
    }

    function onWindowScroll(e) {
      if (listbox && (e.target === listbox || (e.target && listbox.contains && listbox.contains(e.target)))) {
        return;
      }
      cancel(false);
    }

    function onWindowResize() {
      cancel(false);
    }

    function cleanup() {
      window.removeEventListener('scroll', onWindowScroll, true);
      window.removeEventListener('resize', onWindowResize);
      if (listbox && listbox.parentNode) {
        listbox.parentNode.removeChild(listbox);
      }
      listbox = null;
      td.classList.remove('celestial-editing');
      if (activeEditor && activeEditor.td === td) {
        activeEditor = null;
      }
    }

    function moveAfterClose(target, waitForRedraw) {
      if (table.keys) table.keys.enable();
      if (!target) return;

      if (waitForRedraw) {
        pendingFocus[boxId] = {
          pageRow: target.pageRow,
          col: target.col,
          pageDelta: target.pageDelta,
          fromPage: target.fromPage,
          ts: Date.now()
        };
        if (!target.pageDelta) {
          focusCellAt(table, target.pageRow, target.col);
        }
        return;
      }

      if (target.pageDelta) {
        pendingFocus[boxId] = {
          pageRow: target.pageRow,
          col: target.col,
          pageDelta: 0,
          fromPage: target.fromPage,
          ts: Date.now()
        };
        table.page(target.fromPage + target.pageDelta).draw('page');
      } else {
        focusCellAt(table, target.pageRow, target.col);
      }
    }

    function cancel(keepFocus) {
      if (finished) return;
      finished = true;
      cleanup();
      td.textContent = shown;
      if (table.keys) table.keys.enable();
      if (keepFocus) {
        focusCellAt(table, pageRow, col);
      }
    }

    function commit(value, isCode, target) {
      if (finished) return;
      finished = true;
      cleanup();

      var unchanged = isCombo
        ? (isCode ? value === initialCode : (value === initialCode || value === shown))
        : (value === shown);

      if (unchanged) {
        td.textContent = shown;
        moveAfterClose(target, false);
        return;
      }

      td.textContent = value;
      moveAfterClose(target, true);
      Shiny.setInputValue(
        cfg.input,
        { row: origRow, col: col, value: value, is_code: !!isCode },
        { priority: 'event' }
      );
    }

    // --- Combobox helpers ---
    function filterItems(rawQuery) {
      var q = (rawQuery || '').trim().toLowerCase();
      if (!q) return allItems.slice();

      var exact = [];
      var prefix = [];
      var substr = [];
      for (var k = 0; k < labelOptions.length; k++) {
        var o = labelOptions[k];
        var codeStr = String(o.value);
        var nameStr = String(o.name);
        var codeLow = codeStr.toLowerCase();
        var nameLow = nameStr.toLowerCase();
        var item = {
          value: codeStr,
          name: nameStr,
          display: codeStr + ' = ' + nameStr,
          isMissing: false
        };
        if (codeLow === q) {
          exact.push(item);
        } else if (codeLow.indexOf(q) === 0) {
          prefix.push(item);
        } else if (nameLow.indexOf(q) !== -1) {
          substr.push(item);
        }
      }
      if ('(missing)'.indexOf(q) !== -1 || q === 'na') {
        substr.push(missingItem);
      }
      return exact.concat(prefix, substr);
    }

    function positionListbox() {
      if (!listbox) return;
      var rect = td.getBoundingClientRect();
      var minW = Math.max(rect.width, 180);
      var maxW = Math.min(360, window.innerWidth - 8);
      listbox.style.minWidth = minW + 'px';
      listbox.style.maxWidth = maxW + 'px';

      var spaceBelow = window.innerHeight - rect.bottom - 8;
      var spaceAbove = rect.top - 8;
      if (spaceBelow >= 140 || spaceBelow >= spaceAbove) {
        listbox.style.top = (rect.bottom + 2) + 'px';
        listbox.style.bottom = '';
        listbox.style.maxHeight = Math.max(80, Math.min(240, spaceBelow)) + 'px';
      } else {
        listbox.style.top = '';
        listbox.style.bottom = (window.innerHeight - rect.top + 2) + 'px';
        listbox.style.maxHeight = Math.max(80, Math.min(240, spaceAbove)) + 'px';
      }

      var actualW = listbox.offsetWidth || minW;
      var left = Math.max(4, Math.min(rect.left, window.innerWidth - actualW - 4));
      listbox.style.left = left + 'px';
    }

    function updateAriaActive() {
      if (!listbox) return;
      var nodes = listbox.children;
      for (var k = 0; k < nodes.length; k++) {
        var sel = k === activeIdx;
        nodes[k].setAttribute('aria-selected', sel ? 'true' : 'false');
        nodes[k].classList.toggle('is-active', sel);
      }
      if (activeIdx >= 0 && nodes[activeIdx]) {
        input.setAttribute('aria-activedescendant', nodes[activeIdx].id);
        nodes[activeIdx].scrollIntoView({ block: 'nearest' });
      } else {
        input.removeAttribute('aria-activedescendant');
      }
    }

    function renderListbox() {
      if (!listbox) return;
      listbox.innerHTML = '';
      if (!filtered.length) {
        listbox.style.display = 'none';
        input.setAttribute('aria-expanded', 'false');
        input.removeAttribute('aria-activedescendant');
        return;
      }

      listbox.style.display = '';
      input.setAttribute('aria-expanded', 'true');

      for (var k = 0; k < filtered.length; k++) {
        (function (idx, item) {
          var optEl = document.createElement('div');
          optEl.id = listboxId + '-opt-' + idx;
          optEl.className = 'celestial-combo-option' + (item.isMissing ? ' is-missing' : '');
          optEl.setAttribute('role', 'option');
          optEl.setAttribute('aria-selected', idx === activeIdx ? 'true' : 'false');
          optEl.textContent = item.display;
          optEl.addEventListener('mouseenter', function () {
            activeIdx = idx;
            updateAriaActive();
          });
          optEl.addEventListener('click', function (e) {
            e.preventDefault();
            e.stopPropagation();
            commit(item.value, true, computeTarget(0, 0));
          });
          listbox.appendChild(optEl);
        })(k, filtered[k]);
      }

      positionListbox();
      updateAriaActive();
    }

    // Keep clicks inside the input from bubbling to DT row selection.
    input.addEventListener('mousedown', function (e) {
      e.stopPropagation();
    });

    input.addEventListener('keypress', function (e) {
      e.stopPropagation();
    });

    input.addEventListener('keyup', function (e) {
      e.stopPropagation();
    });

    input.addEventListener('keydown', function (e) {
      e.stopPropagation();
      var key = e.key;

      if (isCombo && key === 'ArrowDown') {
        e.preventDefault();
        if (filtered.length) {
          activeIdx = activeIdx < 0 ? 0 : Math.min(filtered.length - 1, activeIdx + 1);
          updateAriaActive();
        }
        return;
      }

      if (isCombo && key === 'ArrowUp') {
        e.preventDefault();
        if (filtered.length) {
          activeIdx = activeIdx < 0 ? filtered.length - 1 : Math.max(0, activeIdx - 1);
          updateAriaActive();
        }
        return;
      }

      if (key === 'Escape') {
        e.preventDefault();
        cancel(true);
        return;
      }

      if (key === 'Enter') {
        e.preventDefault();
        var target = computeTarget(e.shiftKey ? -1 : 1, 0);
        if (isCombo && activeIdx >= 0 && filtered[activeIdx]) {
          commit(filtered[activeIdx].value, true, target);
        } else {
          commit(input.value, false, target);
        }
        return;
      }

      if (key === 'Tab') {
        e.preventDefault();
        var tabTarget = computeTarget(0, e.shiftKey ? -1 : 1);
        if (isCombo && activeIdx >= 0 && filtered[activeIdx]) {
          commit(filtered[activeIdx].value, true, tabTarget);
        } else {
          commit(input.value, false, tabTarget);
        }
      }
    });

    input.addEventListener('blur', function () {
      if (finished) return;
      if (isCombo) {
        cancel(false);
      } else {
        var clickTarget = activeEditor ? activeEditor.clickTarget : null;
        commit(input.value, false, clickTarget);
      }
    });

    if (isCombo) {
      comboSeq += 1;
      listboxId = 'celestial-combo-list-' + comboSeq;
      input.setAttribute('role', 'combobox');
      input.setAttribute('aria-autocomplete', 'list');
      input.setAttribute('aria-expanded', 'true');
      input.setAttribute('aria-controls', listboxId);

      listbox = document.createElement('div');
      listbox.id = listboxId;
      listbox.className = 'celestial-combo-list';
      listbox.setAttribute('role', 'listbox');
      // Prevent mousedown on list/scrollbar from blurring input before click fires.
      listbox.addEventListener('mousedown', function (e) {
        e.preventDefault();
      });
      document.body.appendChild(listbox);

      if (opts.mode === 'replace') {
        filtered = filterItems(input.value);
        activeIdx = filtered.length ? 0 : -1;
      } else if (opts.mode === 'clear') {
        filtered = allItems.slice();
        activeIdx = 0;
      } else {
        filtered = allItems.slice();
        if (shown === '') {
          activeIdx = 0;
        } else if (currentOptIndex >= 0) {
          activeIdx = currentOptIndex + 1;
        } else {
          activeIdx = -1;
        }
      }

      input.addEventListener('input', function () {
        filtered = filterItems(input.value);
        activeIdx = filtered.length ? 0 : -1;
        renderListbox();
      });
    }

    activeEditor = {
      boxId: boxId,
      td: td,
      input: input,
      table: table,
      clickTarget: null,
      cancel: cancel
    };

    td.textContent = '';
    td.classList.add('celestial-editing');
    td.appendChild(input);
    input.focus();

    if (opts.mode === 'replace') {
      input.setSelectionRange(input.value.length, input.value.length);
    } else if (opts.mode === 'edit') {
      input.select();
    }

    if (isCombo) {
      renderListbox();
      window.addEventListener('resize', onWindowResize);
      requestAnimationFrame(function () {
        if (!finished) {
          window.addEventListener('scroll', onWindowScroll, true);
        }
      });
    }
  }

  // With scrollX the header is a separate table; re-measure when the width changes.
  var adjustTimer = null;
  $(window).on('resize', adjustSoon);
  $(document).on('collapsed.pushMenu expanded.pushMenu', adjustSoon);
  function adjustSoon() {
    clearTimeout(adjustTimer);
    adjustTimer = setTimeout(function () {
      if (!activeEditor) $.fn.dataTable.tables({ visible: true, api: true }).columns.adjust();
    }, 350);
  }

  // Capture-phase mousedown: stop DT row selection on data cells (keep col 0 selectable).
  document.addEventListener('mousedown', function (e) {
    if (activeEditor && e.target === activeEditor.input) return;
    var info = getDataCell(e.target);
    if (!info) return;

    if (activeEditor && activeEditor.boxId === info.boxId && activeEditor.td !== info.td) {
      activeEditor.clickTarget = {
        pageDelta: 0,
        fromPage: info.table.page.info().page,
        pageRow: info.pageRow,
        col: info.col
      };
    } else if (!activeEditor && pendingFocus[info.boxId]) {
      pendingFocus[info.boxId] = {
        pageRow: info.pageRow,
        col: info.col,
        pageDelta: 0,
        fromPage: info.table.page.info().page,
        ts: Date.now()
      };
    }

    e.stopPropagation();
  }, true);

  // Capture-phase dblclick: open editor on any data cell (col > 0).
  document.addEventListener('dblclick', function (e) {
    if (activeEditor && e.target === activeEditor.input) return;
    var info = getDataCell(e.target);
    if (!info) return;

    e.stopPropagation();
    e.preventDefault();
    if (activeEditor) return;
    openEditor(info, { mode: 'edit' });
  }, true);

  // Capture-phase keydown: open editor on Enter, F2, Backspace, or printable character.
  document.addEventListener('keydown', function (e) {
    if (activeEditor) return;
    if (e.isComposing || e.keyCode === 229) return;
    // KeyTable re-focuses its cell after a redraw, so drop that before it can
    // take arrow keys from a filter box the user is still typing in.
    if (isFormControl(e.target)) { blurAllGrids(); return; }
    if (e.ctrlKey || e.metaKey || e.altKey) return;

    var found = getFocusedDataCell();
    if (!found) return;

    var key = e.key;
    if ((key === 'Enter' && !e.shiftKey) || key === 'F2') {
      e.preventDefault();
      e.stopPropagation();
      openEditor(found, { mode: 'edit' });
    } else if (key === 'Backspace') {
      e.preventDefault();
      e.stopPropagation();
      openEditor(found, { mode: 'clear' });
    } else if (key && key.length === 1) {
      e.preventDefault();
      e.stopPropagation();
      openEditor(found, { mode: 'replace', initialText: key });
    }
  }, true);

  // Focusing any form control (filters, search box, toolbar) blurs the grid so arrows/typing never hit it.
  document.addEventListener('focusin', function (e) {
    if (activeEditor && e.target === activeEditor.input) return;
    if (!isFormControl(e.target)) return;
    blurAllGrids();
  }, true);
})();
