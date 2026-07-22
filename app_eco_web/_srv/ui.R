library(shiny)
library(shinydashboard)
library(DT)
suppressWarnings(suppressPackageStartupMessages(library(plotly)))

app_css <- "
body, .wrapper, .content-wrapper { font-family: 'Manrope', sans-serif; background:#eef3f7; }
.content-wrapper .content { padding: 14px 16px; }
.ikv-badge { padding: 3px 10px; border-radius: 8px; font-weight: 700; display: inline-block; }
.ikv-good     { background:#00e400; color:#000; }
.ikv-moderate { background:#ffff00; color:#000; }
.ikv-sens     { background:#ff7e00; color:#fff; }
.ikv-bad      { background:#ff0000; color:#fff; }
.ikv-verybad  { background:#8f3f97; color:#fff; }
.ikv-hazard   { background:#7e0023; color:#fff; }
.box { border-radius: 8px; border-top: 0; box-shadow: 0 1px 2px rgba(28,45,56,.12); }
.box-header { padding: 10px 12px 4px; }
.box-body { padding: 10px 12px 12px; }
.filter-panel .box-body { padding-bottom: 8px; }
.filter-panel .form-group { margin-bottom: 10px; }
.filter-actions { display:flex; gap:8px; flex-wrap:wrap; margin:2px 0 10px; }
.filter-actions .btn { flex:1 1 120px; }
.download-actions { display:grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap:8px; margin:4px 0 10px; }
.download-actions .btn { width:100%; text-align:left; }
.job-status { display:inline-block; min-width:84px; padding:3px 8px; border-radius:10px; font-weight:700; text-align:center; }
.job-queued { background:#edf2f7; color:#334155; }
.job-running { background:#dbeafe; color:#1d4ed8; }
.job-done { background:#dcfce7; color:#166534; }
.job-error { background:#fee2e2; color:#991b1b; }
.status-actions { display:flex; gap:8px; justify-content:flex-end; margin-bottom:8px; }
#status_fetch_log, .log-view {
  max-height:360px; overflow:auto; white-space:pre-wrap;
  background:#0f1f2a; color:#d9f0ff; border-radius:8px; padding:12px;
  font-family: Consolas, 'Liberation Mono', monospace; font-size:12px;
}
.small-box { border-radius:8px; overflow:hidden; }
.small-box .inner h3 { font-size:28px; letter-spacing:0; }
.quick-actions { display:grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap:6px; margin:-4px 0 10px; }
.quick-actions .btn { padding-left:6px; padding-right:6px; white-space:normal; line-height:1.15; min-height:34px; }
.quick-actions.quick-actions-4 { grid-template-columns: repeat(2, minmax(0, 1fr)); margin-top:0; }
.eco-calendar-host { position:relative; margin-bottom:10px; }
.eco-calendar-hidden {
  position:absolute !important; width:1px !important; height:1px !important;
  overflow:hidden !important; opacity:0 !important; pointer-events:none !important;
}
.eco-date-picker { margin-bottom:10px; }
.eco-date-title { display:flex; align-items:center; justify-content:space-between; margin:0 0 7px; }
.eco-date-title span:first-child { font-weight:700; color:#1f2f3a; }
.eco-date-icon {
  display:inline-flex; align-items:center; justify-content:center;
  width:34px; height:34px; border-radius:10px;
  background:#fff3df; color:#f59e0b; font-size:16px;
}
.eco-date-picker .form-group { margin-bottom:0; }
.eco-date-picker .input-daterange.input-group { display:grid; grid-template-columns: minmax(0,1fr) 38px minmax(0,1fr); width:100%; }
.eco-date-picker .input-group-addon {
  display:flex; align-items:center; justify-content:center;
  width:38px; padding:0; border:1px solid #d8e1e8; border-left:0; border-right:0;
  background:#fff8ed; color:#a15b00; font-weight:800;
}
.eco-date-picker .form-control {
  height:38px; border:1px solid #cbd6df; background:#fbfdff;
  border-radius:10px; color:#23333d; font-weight:600; box-shadow:none;
}
.eco-date-picker .input-daterange .form-control:first-child { border-radius:10px 0 0 10px; text-align:center; }
.eco-date-picker .input-daterange .form-control:last-child { border-radius:0 10px 10px 0; text-align:center; }
.eco-date-picker.eco-date-single .form-control { border-radius:10px; text-align:center; }
.eco-date-picker .form-control:focus {
  border-color:#f59e0b; box-shadow:0 0 0 3px rgba(245,158,11,.18);
}
.datepicker.dropdown-menu {
  border:0 !important; border-radius:22px !important; padding:16px 18px 14px !important;
  box-shadow:0 18px 46px rgba(28,45,56,.20); font-family:'Manrope', sans-serif;
  min-width:310px; color:#232b33; z-index:3000 !important;
}
.datepicker.dropdown-menu:before, .datepicker.dropdown-menu:after { display:none !important; }
.datepicker table { width:100%; border-collapse:separate; border-spacing:3px; }
.datepicker thead tr:first-child th { height:36px; }
.datepicker .datepicker-switch {
  font-size:16px; font-weight:800; color:#1f2933; border-radius:12px;
}
.datepicker .prev, .datepicker .next {
  border-radius:12px; color:#f59e0b; font-size:18px; font-weight:800;
}
.datepicker .prev:hover, .datepicker .next:hover, .datepicker .datepicker-switch:hover {
  background:#fff3df !important;
}
.datepicker .dow {
  color:#475569; font-size:11px; font-weight:800; text-transform:uppercase; padding:8px 0 6px;
}
.datepicker .dow:first-child, .datepicker .dow:last-child { color:#f59e0b; }
.datepicker td, .datepicker th { border-radius:999px !important; border:0 !important; }
.datepicker td.day {
  width:34px; height:34px; padding:7px 0 !important; font-weight:700; color:#26323c;
}
.datepicker td.day:hover, .datepicker span.month:hover, .datepicker span.year:hover, .datepicker span.decade:hover {
  background:#fff0d6 !important; color:#9a5a00 !important;
}
.datepicker td.old, .datepicker td.new { color:#c5cdd6 !important; }
.datepicker td.today, .datepicker td.today:hover {
  background:#fff8ed !important; color:#f59e0b !important;
  box-shadow:inset 0 -2px 0 #f59e0b;
}
.datepicker td.active, .datepicker td.active:hover,
.datepicker span.active, .datepicker span.active:hover {
  background:#ffad32 !important; color:#fff !important; text-shadow:none !important;
  box-shadow:0 6px 14px rgba(245,158,11,.26);
}
.datepicker td.range, .datepicker td.range:hover {
  background:#fff0d6 !important; color:#26323c !important;
}
.datepicker span.month, .datepicker span.year, .datepicker span.decade {
  border-radius:12px !important; font-weight:700;
}
.eco-calendar { position:relative; margin-bottom:10px; z-index:20; }
.eco-calendar-label { display:flex; align-items:center; justify-content:space-between; margin:0 0 7px; }
.eco-calendar-label-text { font-weight:700; color:#1f2f3a; }
.eco-calendar-badge {
  position:relative; display:inline-flex; align-items:center; justify-content:center;
  width:40px; height:36px; border-radius:9px;
  background:linear-gradient(180deg,#ffb63b,#ff9827); color:#fff;
  box-shadow:0 8px 18px rgba(245,158,11,.22); font-weight:900;
}
.eco-calendar-badge:before, .eco-calendar-badge:after {
  content:''; position:absolute; top:-5px; width:5px; height:10px; border-radius:4px; background:#f26f33;
}
.eco-calendar-badge:before { left:10px; }
.eco-calendar-badge:after { right:10px; }
.eco-calendar-badge-day { font-size:18px; line-height:1; }
.eco-calendar-fields { display:grid; grid-template-columns:minmax(0,1fr) 34px minmax(0,1fr); align-items:stretch; width:100%; }
.eco-calendar.eco-calendar-single .eco-calendar-fields { grid-template-columns:minmax(0,1fr); }
.eco-calendar-field {
  border:1px solid #cbd6df; background:#fbfdff; color:#1f2f3a;
  min-height:42px; border-radius:10px; padding:6px 10px; text-align:left;
  display:flex; flex-direction:column; justify-content:center; gap:2px; cursor:pointer;
  box-shadow:none; transition:border-color .12s ease, box-shadow .12s ease, background .12s ease;
}
.eco-calendar-field:hover, .eco-calendar.open .eco-calendar-field.active {
  border-color:#f59e0b; box-shadow:0 0 0 3px rgba(245,158,11,.15); background:#fffaf0;
}
.eco-calendar-field-caption { font-size:11px; color:#64748b; font-weight:800; text-transform:uppercase; }
.eco-calendar-field-value { font-size:13px; color:#1f2f3a; font-weight:800; white-space:nowrap; overflow:hidden; text-overflow:ellipsis; }
.eco-calendar-separator {
  display:flex; align-items:center; justify-content:center;
  border-top:1px solid #cbd6df; border-bottom:1px solid #cbd6df;
  background:#fff8ed; color:#a15b00; font-weight:900;
}
.eco-calendar-panel {
  display:none; position:absolute; left:0; top:calc(100% + 10px);
  width:360px; max-width:min(360px, calc(100vw - 40px));
  background:#fff; border:1px solid rgba(148,163,184,.22); border-radius:24px;
  box-shadow:0 22px 58px rgba(28,45,56,.24); padding:18px; z-index:5000;
}
.eco-calendar.open .eco-calendar-panel { display:block; }
.eco-calendar-panel-head { display:flex; align-items:flex-start; justify-content:space-between; gap:12px; margin-bottom:12px; }
.eco-calendar-panel-title { font-size:20px; font-weight:900; color:#1f2933; line-height:1.1; }
.eco-calendar-controls { display:flex; gap:8px; margin-top:12px; }
.eco-calendar-select {
  border:0; border-radius:8px; background:#f1f5f9; color:#1f2933;
  font-size:13px; font-weight:800; padding:7px 28px 7px 10px; height:34px;
}
.eco-calendar-weekdays, .eco-calendar-days { display:grid; grid-template-columns:repeat(7, minmax(0, 1fr)); }
.eco-calendar-weekdays { gap:4px; margin:8px 0 4px; }
.eco-calendar-weekday {
  color:#475569; font-size:10px; line-height:28px; text-align:center;
  font-weight:900; text-transform:uppercase;
}
.eco-calendar-weekday.weekend { color:#f59e0b; }
.eco-calendar-days { gap:4px; }
.eco-calendar-day {
  width:100%; aspect-ratio:1 / 1; border:0; border-radius:999px; background:transparent;
  color:#26323c; font-size:12px; font-weight:800; cursor:pointer;
}
.eco-calendar-day:hover { background:#fff0d6; color:#9a5a00; }
.eco-calendar-day.muted { color:#c5cdd6; }
.eco-calendar-day.empty { visibility:hidden; pointer-events:none; }
.eco-calendar-day.weekend { color:#f59e0b; }
.eco-calendar-day.in-range { background:#fff1d8; color:#26323c; }
.eco-calendar-day.selected {
  background:#ffad32; color:#fff; box-shadow:0 7px 16px rgba(245,158,11,.28);
}
.eco-calendar-day.today:not(.selected) { box-shadow:inset 0 -2px 0 #f59e0b; color:#f59e0b; }
.eco-calendar-day:disabled { color:#d7dee8; cursor:not-allowed; background:transparent; box-shadow:none; }
.eco-calendar-confirm {
  display:block; width:160px; margin:16px auto 0; border:0; border-radius:10px;
  background:#ffad32; color:#fff; font-weight:900; padding:10px 14px;
  box-shadow:0 9px 18px rgba(245,158,11,.24);
}
.eco-calendar-confirm:hover { background:#f59e0b; color:#fff; }
@media (max-width: 768px) {
  .eco-calendar-panel { position:fixed; left:16px; right:16px; top:96px; width:auto; max-width:none; }
}
.selectize-control.multi .selectize-input > div { background:#e8f3f8; border:1px solid #b9d8e4; color:#173544; }
.filter-panel .selectize-input { max-height: 96px; overflow-y: auto; }
.help-mini { color:#667; font-size:12px; margin-top:-4px; margin-bottom:8px; }
.btn-primary { background:#2f83b7; border-color:#2a76a4; }
.table-box .box-body { padding-top: 4px; }
.dataTables_wrapper { font-size: 13px; color:#1d2b34; }
.dataTables_wrapper .dataTables_length,
.dataTables_wrapper .dataTables_filter,
.dataTables_wrapper .dataTables_info,
.dataTables_wrapper .dataTables_paginate { padding: 8px 0; }
.dataTables_wrapper .dataTables_filter input {
  border:1px solid #bfcbd5; border-radius:6px; padding:5px 8px; margin-left:8px;
}
.dataTables_wrapper .dataTables_length select {
  border:1px solid #bfcbd5; border-radius:6px; padding:4px 24px 4px 6px;
}
.dataTables_scroll { border:1px solid #d8e1e8; border-radius:8px; overflow:hidden; background:#fff; }
table.dataTable { margin:0 !important; border-collapse: separate !important; border-spacing:0; }
table.dataTable thead th {
  background:#f5f8fa; color:#243642; font-weight:700; border-bottom:1px solid #d8e1e8 !important;
  padding:9px 10px !important; white-space:nowrap;
}
table.dataTable.compact tbody td {
  padding:7px 10px !important; vertical-align:middle; border-top:1px solid #eef2f5;
  white-space:nowrap;
}
table.dataTable.compact tbody td.dt-wrap { white-space:normal; min-width:180px; max-width:260px; line-height:1.25; }
table.dataTable.stripe tbody tr.odd, table.dataTable.display tbody tr.odd { background:#fbfcfd; }
table.dataTable.hover tbody tr:hover, table.dataTable.display tbody tr:hover { background:#edf6fb !important; }
.dataTables_wrapper .dataTables_paginate .paginate_button.current {
  background:#2f83b7 !important; color:#fff !important; border:1px solid #2f83b7 !important; border-radius:6px;
}
.skin-blue .main-header .logo { background: linear-gradient(135deg,#16526b,#1f8a62); font-weight:700; }
.skin-blue .main-header .navbar { background: linear-gradient(135deg,#2f7faa,#35a272); }
.skin-blue .main-sidebar { background: linear-gradient(180deg,#162b38,#1b3645); }
"

eco_calendar_js <- "
(function() {
  if (!window.jQuery) return;

  var MONTHS = [
    'Январь', 'Февраль', 'Март', 'Апрель', 'Май', 'Июнь',
    'Июль', 'Август', 'Сентябрь', 'Октябрь', 'Ноябрь', 'Декабрь'
  ];

  function pad(value) {
    return String(value).padStart(2, '0');
  }

  function parseDate(value) {
    if (!value) return null;
    var text = String(value).trim().slice(0, 10);
    var parts;
    if (/^\\d{2}\\.\\d{2}\\.\\d{4}$/.test(text)) {
      var ruParts = text.split('.').map(Number);
      parts = [ruParts[2], ruParts[1], ruParts[0]];
    } else {
      parts = text.split('-').map(Number);
    }
    if (parts.length !== 3 || parts.some(function(x) { return Number.isNaN(x); })) return null;
    var date = new Date(parts[0], parts[1] - 1, parts[2]);
    if (date.getFullYear() !== parts[0] || date.getMonth() !== parts[1] - 1 || date.getDate() !== parts[2]) return null;
    return date;
  }

  function formatDate(date) {
    if (!date) return '';
    return date.getFullYear() + '-' + pad(date.getMonth() + 1) + '-' + pad(date.getDate());
  }

  function formatDisplayDate(date) {
    if (!date) return '';
    return pad(date.getDate()) + '.' + pad(date.getMonth() + 1) + '.' + date.getFullYear();
  }

  function sameDate(a, b) {
    return !!a && !!b &&
      a.getFullYear() === b.getFullYear() &&
      a.getMonth() === b.getMonth() &&
      a.getDate() === b.getDate();
  }

  function dateKey(date) {
    return date ? formatDate(date) : '';
  }

  function isBefore(a, b) {
    return !!a && !!b && a.getTime() < b.getTime();
  }

  function isAfter(a, b) {
    return !!a && !!b && a.getTime() > b.getTime();
  }

  function clampDate(date, minDate, maxDate) {
    if (!date) return null;
    if (minDate && isBefore(date, minDate)) return new Date(minDate.getFullYear(), minDate.getMonth(), minDate.getDate());
    if (maxDate && isAfter(date, maxDate)) return new Date(maxDate.getFullYear(), maxDate.getMonth(), maxDate.getDate());
    return date;
  }

  function hiddenDateInput(inputId) {
    var holder = $('#' + inputId);
    if (holder.is('input')) return holder;
    return holder.find('input').first();
  }

  function setInputDate($input, value) {
    if (!$input.length) return;
    try {
      if ($input.data('datepicker')) {
        $input.datepicker('update', value);
      } else {
        $input.val(value);
      }
    } catch (error) {
      $input.val(value);
    }
    $input.trigger('change');
  }

  function getHiddenState(inputId, mode) {
    if (mode === 'range') {
      var inputs = $('#' + inputId).find('input');
      return {
        start: parseDate(inputs.eq(0).val()),
        end: parseDate(inputs.eq(1).val())
      };
    }
    return {
      start: parseDate(hiddenDateInput(inputId).val()),
      end: null
    };
  }

  function setHiddenState(inputId, mode, state) {
    if (mode === 'range') {
      var inputs = $('#' + inputId).find('input');
      setInputDate(inputs.eq(0), formatDate(state.start));
      setInputDate(inputs.eq(1), formatDate(state.end));
      return;
    }
    setInputDate(hiddenDateInput(inputId), formatDate(state.start));
  }

  function pushShinyState(inputId, mode, state) {
    if (!window.Shiny) return;
    var value = mode === 'range' ? [formatDate(state.start), formatDate(state.end)] : formatDate(state.start);
    [inputId, inputId + ':shiny.date'].forEach(function(key) {
      if (window.Shiny.setInputValue) {
        window.Shiny.setInputValue(key, value, { priority: 'event' });
      } else if (window.Shiny.onInputChange) {
        window.Shiny.onInputChange(key, value);
      }
    });
  }

  function updateHiddenFromState($calendar) {
    var state = $calendar.data('ecoCalendarState');
    if (!state) return;
    setHiddenState(state.inputId, state.mode, state);
    pushShinyState(state.inputId, state.mode, state);
  }

  function updateFieldLabels($calendar) {
    var state = $calendar.data('ecoCalendarState');
    if (!state) return;
    $calendar.find('.eco-calendar-field[data-part=start] .eco-calendar-field-value').text(formatDisplayDate(state.start) || '--');
    $calendar.find('.eco-calendar-field[data-part=end] .eco-calendar-field-value').text(formatDisplayDate(state.end) || '--');
    var activeDate = state.activePart === 'end' ? state.end : state.start;
    $calendar.find('.eco-calendar-badge-day').text(activeDate ? pad(activeDate.getDate()) : '--');
    $calendar.find('.eco-calendar-field').removeClass('active');
    $calendar.find('.eco-calendar-field[data-part=' + state.activePart + ']').addClass('active');
  }

  function fillControls($calendar) {
    var state = $calendar.data('ecoCalendarState');
    var monthSelect = $calendar.find('.eco-calendar-month');
    var yearSelect = $calendar.find('.eco-calendar-year');
    if (monthSelect.children().length === 0) {
      MONTHS.forEach(function(month, index) {
        monthSelect.append($('<option/>').val(index).text(month));
      });
    }
    if (yearSelect.children().length === 0) {
      var minYear = state.minDate ? state.minDate.getFullYear() : new Date().getFullYear() - 5;
      var maxYear = state.maxDate ? state.maxDate.getFullYear() : new Date().getFullYear() + 1;
      if (minYear > maxYear) {
        var tmp = minYear;
        minYear = maxYear;
        maxYear = tmp;
      }
      for (var year = minYear; year <= maxYear; year += 1) {
        yearSelect.append($('<option/>').val(year).text(year));
      }
    }
  }

  function updateControls($calendar) {
    var state = $calendar.data('ecoCalendarState');
    if (!state.viewDate) {
      state.viewDate = state.activePart === 'end' ? state.end : state.start;
    }
    if (!state.viewDate) state.viewDate = clampDate(new Date(), state.minDate, state.maxDate);
    if (!state.viewDate) state.viewDate = new Date();
    $calendar.find('.eco-calendar-month').val(state.viewDate.getMonth());
    $calendar.find('.eco-calendar-year').val(state.viewDate.getFullYear());
  }

  function inSelectedRange(state, date) {
    return state.mode === 'range' &&
      state.start && state.end &&
      date.getTime() >= state.start.getTime() &&
      date.getTime() <= state.end.getTime();
  }

  function isDisabled(state, date) {
    return (state.minDate && isBefore(date, state.minDate)) ||
      (state.maxDate && isAfter(date, state.maxDate));
  }

  function renderDays($calendar) {
    var state = $calendar.data('ecoCalendarState');
    var grid = $calendar.find('.eco-calendar-days');
    var today = new Date();
    var year = state.viewDate.getFullYear();
    var month = state.viewDate.getMonth();
    var firstDay = new Date(year, month, 1);
    var daysInMonth = new Date(year, month + 1, 0).getDate();
    var leadingBlanks = firstDay.getDay();

    grid.empty();
    for (var blank = 0; blank < leadingBlanks; blank += 1) {
      grid.append($('<span/>', {
        class: 'eco-calendar-day empty',
        'aria-hidden': 'true'
      }));
    }

    for (var day = 1; day <= daysInMonth; day += 1) {
      var cellDate = new Date(year, month, day);
      var classes = ['eco-calendar-day'];
      if (cellDate.getDay() === 0 || cellDate.getDay() === 6) classes.push('weekend');
      if (sameDate(cellDate, today)) classes.push('today');
      if (sameDate(cellDate, state.start) || sameDate(cellDate, state.end)) classes.push('selected');
      if (inSelectedRange(state, cellDate)) classes.push('in-range');

      var button = $('<button/>', {
        type: 'button',
        class: classes.join(' '),
        text: String(day),
        'data-date': dateKey(cellDate)
      });
      if (isDisabled(state, cellDate)) button.prop('disabled', true);
      grid.append(button);
    }
  }

  function renderCalendar($calendar) {
    fillControls($calendar);
    updateControls($calendar);
    updateFieldLabels($calendar);
    renderDays($calendar);
  }

  function selectDay($calendar, date) {
    var state = $calendar.data('ecoCalendarState');
    if (!state || !date || isDisabled(state, date)) return;
    date = new Date(date.getFullYear(), date.getMonth(), date.getDate());

    if (state.mode === 'range') {
      if (state.activePart === 'end') {
        state.end = date;
        if (!state.start || isAfter(state.start, state.end)) state.start = date;
      } else {
        state.start = date;
        if (!state.end || isAfter(state.start, state.end)) state.end = date;
        state.activePart = 'end';
      }
    } else {
      state.start = date;
    }

    state.viewDate = new Date(date.getFullYear(), date.getMonth(), 1);
    updateHiddenFromState($calendar);
    renderCalendar($calendar);
  }

  function syncFromHidden($calendar) {
    var state = $calendar.data('ecoCalendarState');
    if (!state) return;
    var hiddenState = getHiddenState(state.inputId, state.mode);
    if (hiddenState.start) state.start = hiddenState.start;
    if (state.mode === 'range' && hiddenState.end) state.end = hiddenState.end;
    if (state.mode === 'range' && state.start && state.end && isAfter(state.start, state.end)) {
      var tmp = state.start;
      state.start = state.end;
      state.end = tmp;
    }
    state.viewDate = state.activePart === 'end' ? state.end : state.start;
    renderCalendar($calendar);
  }

  function openCalendar($calendar, part) {
    var state = $calendar.data('ecoCalendarState');
    if (!state) return;
    state.activePart = part || 'start';
    state.viewDate = state.activePart === 'end' ? state.end : state.start;
    $('.eco-calendar').not($calendar).removeClass('open');
    $calendar.addClass('open');
    renderCalendar($calendar);
  }

  function initCalendar(index, element) {
    var $calendar = $(element);
    if ($calendar.data('ecoCalendarReady')) return;
    var inputId = $calendar.data('input-id');
    var mode = $calendar.data('mode') || 'single';
    var minDate = parseDate($calendar.data('min'));
    var maxDate = parseDate($calendar.data('max'));
    var fallbackStart = parseDate($calendar.data('start'));
    var fallbackEnd = parseDate($calendar.data('end')) || fallbackStart;
    var hiddenState = getHiddenState(inputId, mode);

    var state = {
      inputId: inputId,
      mode: mode,
      minDate: minDate,
      maxDate: maxDate,
      start: hiddenState.start || fallbackStart || clampDate(new Date(), minDate, maxDate),
      end: mode === 'range' ? (hiddenState.end || fallbackEnd || fallbackStart || clampDate(new Date(), minDate, maxDate)) : null,
      activePart: 'start',
      viewDate: null
    };

    if (state.mode === 'range' && state.start && state.end && isAfter(state.start, state.end)) {
      var tmp = state.start;
      state.start = state.end;
      state.end = tmp;
    }

    $calendar.data('ecoCalendarReady', true);
    $calendar.data('ecoCalendarState', state);

    $calendar.on('click', '.eco-calendar-field', function(event) {
      event.preventDefault();
      event.stopPropagation();
      openCalendar($calendar, $(this).data('part') || 'start');
    });

    $calendar.on('change', '.eco-calendar-month, .eco-calendar-year', function() {
      var month = Number($calendar.find('.eco-calendar-month').val());
      var year = Number($calendar.find('.eco-calendar-year').val());
      state.viewDate = new Date(year, month, 1);
      renderCalendar($calendar);
    });

    $calendar.find('.eco-calendar-days').on('click', '.eco-calendar-day', function(event) {
      event.preventDefault();
      selectDay($calendar, parseDate($(this).data('date')));
    });

    $calendar.find('.eco-calendar-confirm').on('click', function(event) {
      event.preventDefault();
      $calendar.removeClass('open');
    });

    $calendar.find('.eco-calendar-panel').on('click', function(event) {
      event.stopPropagation();
    });

    var hiddenInputs = mode === 'range' ? $('#' + inputId).find('input') : hiddenDateInput(inputId);
    hiddenInputs.on('change changeDate', function() {
      window.setTimeout(function() { syncFromHidden($calendar); }, 0);
    });

    renderCalendar($calendar);
  }

  $(function() {
    $('.eco-calendar').each(initCalendar);
    $(document).on('click', function() {
      $('.eco-calendar').removeClass('open');
    });
    $(document).on('keydown', function(event) {
      if (event.key === 'Escape') $('.eco-calendar').removeClass('open');
    });
  });
})();
"

date_iso <- function(x) format(as.Date(x), "%Y-%m-%d")
date_display <- function(x) format(as.Date(x), "%d.%m.%Y")
calendar_max_date <- function() Sys.Date() + 3660

eco_calendar_weekdays <- function() {
  days <- c("ВС", "ПН", "ВТ", "СР", "ЧТ", "ПТ", "СБ")
  lapply(seq_along(days), function(i) {
    span(
      class = paste("eco-calendar-weekday", if (i %in% c(1, 7)) "weekend" else ""),
      days[[i]]
    )
  })
}

eco_calendar_panel <- function() {
  div(
    class = "eco-calendar-panel",
    div(
      class = "eco-calendar-panel-head",
      div(
        div(class = "eco-calendar-panel-title", "Выберите дату"),
        div(
          class = "eco-calendar-controls",
          tags$select(class = "eco-calendar-select eco-calendar-month", `aria-label` = "Месяц"),
          tags$select(class = "eco-calendar-select eco-calendar-year", `aria-label` = "Год")
        )
      ),
      span(class = "eco-calendar-badge", span(class = "eco-calendar-badge-day", "--"))
    ),
    div(class = "eco-calendar-weekdays", eco_calendar_weekdays()),
    div(class = "eco-calendar-days"),
    tags$button(type = "button", class = "eco-calendar-confirm", "Подтвердить")
  )
}

eco_calendar_field <- function(part, caption, value, active = FALSE) {
  tags$button(
    type = "button",
    class = paste("eco-calendar-field", if (active) "active" else ""),
    `data-part` = part,
    span(class = "eco-calendar-field-caption", caption),
    span(class = "eco-calendar-field-value", date_display(value))
  )
}

eco_date_range_input <- function(inputId, label, start, end, min = as.Date("2023-01-01"), max = calendar_max_date()) {
  start <- as.Date(start)
  end <- as.Date(end)
  min <- as.Date(min)
  max <- as.Date(max)

  div(
    class = "eco-calendar-host",
    div(
      class = "eco-calendar-hidden",
      dateRangeInput(
        inputId, label = NULL,
        start = start, end = end, min = min, max = max,
        format = "yyyy-mm-dd", separator = " - ",
        weekstart = 0, language = "ru", startview = "month"
      )
    ),
    div(
      class = "eco-calendar eco-calendar-range",
      `data-input-id` = inputId,
      `data-mode` = "range",
      `data-start` = date_iso(start),
      `data-end` = date_iso(end),
      `data-min` = date_iso(min),
      `data-max` = date_iso(max),
      div(
        class = "eco-calendar-label",
        span(class = "eco-calendar-label-text", label),
        span(class = "eco-calendar-badge", span(class = "eco-calendar-badge-day", format(start, "%d")))
      ),
      div(
        class = "eco-calendar-fields",
        eco_calendar_field("start", "Начало", start, active = TRUE),
        div(class = "eco-calendar-separator", "-"),
        eco_calendar_field("end", "Конец", end)
      ),
      eco_calendar_panel()
    )
  )
}

eco_date_input <- function(inputId, label, value, min = as.Date("2023-01-01"), max = calendar_max_date()) {
  value <- as.Date(value)
  min <- as.Date(min)
  max <- as.Date(max)

  div(
    class = "eco-calendar-host",
    div(
      class = "eco-calendar-hidden",
      dateInput(
        inputId, label = NULL, value = value, min = min, max = max,
        format = "yyyy-mm-dd", weekstart = 0, language = "ru", startview = "month"
      )
    ),
    div(
      class = "eco-calendar eco-calendar-single",
      `data-input-id` = inputId,
      `data-mode` = "single",
      `data-start` = date_iso(value),
      `data-min` = date_iso(min),
      `data-max` = date_iso(max),
      div(
        class = "eco-calendar-label",
        span(class = "eco-calendar-label-text", label),
        span(class = "eco-calendar-badge", span(class = "eco-calendar-badge-day", format(value, "%d")))
      ),
      div(
        class = "eco-calendar-fields",
        eco_calendar_field("start", "Дата", value, active = TRUE)
      ),
      eco_calendar_panel()
    )
  )
}

ui <- dashboardPage(
  dashboardHeader(title = "ЭкоМониторинг", titleWidth = 250),
  dashboardSidebar(
    width = 250,
    sidebarMenu(
      menuItem("По станции",   tabName = "station",  icon = icon("chart-line")),
      menuItem("Обзор ИКВ",   tabName = "overview", icon = icon("wind")),
      menuItem("Сырые без фильтра", tabName = "unfiltered", icon = icon("database")),
      menuItem("Статус",      tabName = "status",   icon = icon("server")),
      menuItem("Скачать",     tabName = "download", icon = icon("download"))
    )
  ),
  dashboardBody(
    tags$head(
      tags$link(rel = "icon", href = "data:image/x-icon;base64,AAABAAEAEBAAAAAAIABoBAAAFgAAACgAAAAQAAAAIAAAAAEAIAAAAAAAQAQAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"),
      htmltools::attachDependencies(
        tags$meta(name = "plotly-main-bundle", content = "loaded"),
        plotly:::plotlyMainBundle()
      ),
      tags$link(rel="preconnect", href="https://fonts.googleapis.com"),
      tags$link(rel="stylesheet",
                href="https://fonts.googleapis.com/css2?family=Manrope:wght@400;600;700&display=swap"),
      tags$style(HTML(app_css)),
      tags$script(HTML(eco_calendar_js))
    ),
    tabItems(

      # ── Station tab ──────────────────────────────────────────────────────────
      tabItem(tabName = "station",
        fluidRow(
          box(width = 12, title = "Фильтры", solidHeader = TRUE, status = "primary", class = "filter-panel",
            fluidRow(
              column(width = 4,
                uiOutput("city_select_ui"),
                uiOutput("station_select_ui"),
                div(class = "filter-actions",
                  actionButton("btn_station_all", label = tagList(icon("check"), "Все станции"), class = "btn-default btn-sm"),
                  actionButton("btn_station_clear", label = tagList(icon("times"), "Очистить"), class = "btn-default btn-sm")
                )
              ),
              column(width = 3,
                eco_date_range_input("sel_range", "Период", start = Sys.Date() - 7, end = Sys.Date()),
                div(class = "quick-actions quick-actions-4",
                  actionButton("btn_range_today", label = tagList(icon("calendar-day"), "Сегодня"), class = "btn-default btn-sm"),
                  actionButton("btn_range_7", label = tagList(icon("calendar-week"), "7 дней"), class = "btn-default btn-sm"),
                  actionButton("btn_range_month", label = tagList(icon("calendar-alt"), "Месяц"), class = "btn-default btn-sm"),
                  actionButton("btn_range_year", label = tagList(icon("calendar"), "Год"), class = "btn-default btn-sm")
                )
              ),
              column(width = 2,
                selectInput("view_type", "Детализация",
                  choices = c("20 минут" = "raw20", "Почасово" = "hourly", "По дням" = "daily"),
                  selected = "raw20"),
                selectInput("plot_metric", "Показатель",
                  choices = c("ИКВ" = "IKV", "NO2" = "NO2", "CO" = "CO", "SO2" = "SO2",
                              "O3" = "O3", "PM10" = "PM10", "PM2.5" = "PM2.5"),
                  selected = "NO2")
              ),
              column(width = 3,
                tags$label("Действие"),
                actionButton("btn_load", "Загрузить", class = "btn-primary btn-block"),
                br(),
                uiOutput("data_info_ui")
              )
            )
          )
        ),
        fluidRow(uiOutput("ikv_boxes")),
        fluidRow(
          box(width = 12, title = "График",
            plotlyOutput("conc_plot", height = "420px"))
        ),
        fluidRow(
          box(width = 12, title = "Таблица данных", class = "table-box",
            DTOutput("station_table"))
        )
      ),

      # ── Overview tab ─────────────────────────────────────────────────────────
      tabItem(tabName = "overview",
        fluidRow(
          box(width = 3, title = "Параметры",
            uiOutput("ov_city_ui"),
            eco_date_input("ov_date", "Дата", value = Sys.Date()),
            div(class = "quick-actions",
              actionButton("btn_ov_today", label = tagList(icon("calendar-day"), "Сегодня"), class = "btn-default btn-sm"),
              actionButton("btn_ov_yesterday", label = tagList(icon("history"), "Вчера"), class = "btn-default btn-sm"),
              actionButton("btn_ov_week", label = tagList(icon("calendar-week"), "7 дней назад"), class = "btn-default btn-sm")
            ),
            selectInput("ov_hour", "Час (UTC+5)",
              choices = sprintf("%02d:00", 0:23), selected = "12:00"),
            actionButton("btn_ov", "Обновить", class = "btn-primary btn-block")
          ),
          box(width = 9, title = "ИКВ по всем станциям", class = "table-box",
            DTOutput("ov_table"))
        )
      ),

      tabItem(tabName = "unfiltered",
        fluidRow(
          box(width = 6, title = "Данные за период",
            eco_date_range_input("unf_range", "Период", start = Sys.Date() - 7, end = Sys.Date()),
            div(class = "quick-actions quick-actions-4",
              actionButton("btn_unf_today", label = tagList(icon("calendar-day"), "Сегодня"), class = "btn-default btn-sm"),
              actionButton("btn_unf_7", label = tagList(icon("calendar-week"), "7 дней"), class = "btn-default btn-sm"),
              actionButton("btn_unf_month", label = tagList(icon("calendar-alt"), "Месяц"), class = "btn-default btn-sm"),
              actionButton("btn_unf_year", label = tagList(icon("calendar"), "Год"), class = "btn-default btn-sm")
            ),
            uiOutput("unf_city_ui"),
            uiOutput("unf_station_ui"),
            div(class = "filter-actions",
              actionButton("btn_unf_all", label = tagList(icon("check"), "Все станции"), class = "btn-default btn-sm"),
              actionButton("btn_unf_clear", label = tagList(icon("times"), "Очистить"), class = "btn-default btn-sm")
            ),
            br(),
            div(class = "download-actions",
              actionButton("btn_job_unfiltered_hourly", label = tagList(icon("clock"), "Почасовые ZIP"), class = "btn-primary"),
              actionButton("btn_job_unfiltered", label = tagList(icon("stream"), "20-минутные ZIP"), class = "btn-primary"),
              actionButton("btn_job_unfiltered_daily", label = tagList(icon("calendar-day"), "Дневная сводка"), class = "btn-default"),
              actionButton("btn_job_unfiltered_period", label = tagList(icon("file-excel"), "Итог за период"), class = "btn-default")
            ),
            tags$p(class = "help-mini", style = "margin-top:10px;",
              "Нажмите кнопку подготовки. Можно закрыть вкладку и позже скачать готовый файл из таблицы статусов.")
          ),
          box(width = 6, title = "Годовой отчет",
            uiOutput("unf_year_ui"),
            tags$p(class = "help-mini",
              "Выберите год отдельно от периода выше. Задачи выполняются по очереди, чтобы сервер не перегружался."),
            actionButton("btn_job_unfiltered_annual", label = tagList(icon("file-excel"), "Подготовить годовой итог"), class = "btn-primary")
          )
        ),
        fluidRow(
          box(width = 12, title = "Фоновые выгрузки", class = "table-box",
            div(class = "filter-actions",
              actionButton("btn_unf_jobs_refresh", label = tagList(icon("sync"), "Обновить"), class = "btn-default btn-sm")
            ),
            tags$p(class = "help-mini",
              tagList(
                "Готовые файлы хранятся 2 дня. Данные берутся из EcoWeb Averages без фильтра >30/>35 и без удаления отрицательных значений. ",
                tags$b("ZIP и Дневная сводка"), " отдаются как сырые значения без ИКВ. ",
                tags$b("Итог за период"), " и ", tags$b("Годовой итог"),
                " формируются по тому же шаблону ИКВ, что и во вкладке «Скачать», но из неотфильтрованных суточных средних."
              )),
            DTOutput("unfiltered_jobs_table"))
        )
      ),

      tabItem(tabName = "status",
        fluidRow(
          box(width = 12, title = "Состояние данных и очереди",
            div(class = "status-actions",
              actionButton("btn_status_refresh", label = tagList(icon("sync"), "Обновить"), class = "btn-default btn-sm")
            ),
            uiOutput("status_cards")
          )
        ),
        fluidRow(
          box(width = 7, title = "Покрытие данных по годам", class = "table-box",
            DTOutput("status_data_table")
          ),
          box(width = 5, title = "Очередь выгрузок", class = "table-box",
            DTOutput("status_queue_table")
          )
        ),
        fluidRow(
          box(width = 12, title = "Последние строки обработки",
            verbatimTextOutput("status_fetch_log")
          )
        )
      ),

      # ── Download tab ─────────────────────────────────────────────────────────
      tabItem(tabName = "download",
        fluidRow(
          box(width = 6, title = "Данные за период",
            eco_date_range_input("dl_range", "Период", start = Sys.Date() - 7, end = Sys.Date()),
            div(class = "quick-actions quick-actions-4",
              actionButton("btn_dl_today", label = tagList(icon("calendar-day"), "Сегодня"), class = "btn-default btn-sm"),
              actionButton("btn_dl_7", label = tagList(icon("calendar-week"), "7 дней"), class = "btn-default btn-sm"),
              actionButton("btn_dl_month", label = tagList(icon("calendar-alt"), "Месяц"), class = "btn-default btn-sm"),
              actionButton("btn_dl_year", label = tagList(icon("calendar"), "Год"), class = "btn-default btn-sm")
            ),
            uiOutput("dl_city_ui"),
            uiOutput("dl_station_ui"),
            div(class = "filter-actions",
              actionButton("btn_dl_all", label = tagList(icon("check"), "Все станции"), class = "btn-default btn-sm"),
              actionButton("btn_dl_clear", label = tagList(icon("times"), "Очистить"), class = "btn-default btn-sm")
            ),
            br(),
            div(class = "download-actions",
              actionButton("btn_job_hourly", label = tagList(icon("clock"), "Почасовые ZIP"), class = "btn-primary"),
              actionButton("btn_job_raw20", label = tagList(icon("stream"), "20-минутные ZIP"), class = "btn-primary"),
              actionButton("btn_job_daily", label = tagList(icon("calendar-day"), "Дневная сводка"), class = "btn-default"),
              actionButton("btn_job_period", label = tagList(icon("file-excel"), "Итог за период"), class = "btn-default")
            ),
            tags$p(class = "help-mini", style = "margin-top:10px;",
              "Нажмите кнопку подготовки. Можно закрыть вкладку и позже скачать готовый файл из таблицы статусов.")
          ),
          box(width = 6, title = "Годовой отчет",
            uiOutput("dl_year_ui"),
            tags$p(class = "help-mini",
              "Выберите год отдельно от периода выше. Задачи выполняются по очереди, чтобы сервер не перегружался."),
            actionButton("btn_job_annual", label = tagList(icon("file-excel"), "Подготовить годовой итог"), class = "btn-primary")
          )
        ),
        fluidRow(
          box(width = 12, title = "Фоновые выгрузки", class = "table-box",
            div(class = "filter-actions",
              actionButton("btn_jobs_refresh", label = tagList(icon("sync"), "Обновить"), class = "btn-default btn-sm")
            ),
            tags$p(class = "help-mini",
              "Готовые файлы хранятся 2 дня. Для проверки новых статусов нажмите «Обновить»."),
            DTOutput("export_jobs_table")
          )
        )
      )
    )
  )
)
