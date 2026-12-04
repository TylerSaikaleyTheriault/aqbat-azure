// tables examples: https://wet-boew.github.io/v4.0-ci/demos/tables/tables-en.html
// tables docs: https://wet-boew.github.io/wet-boew-styleguide/design/tables-en.html
// tables plugins: https://wet-boew.github.io/v4.0-ci/docs/ref/tables/tables-en.html

// WET Tables integration with R Shiny
$(document).ready(function() {
  // Extract plain text from a value that may include HTML. Use the browser
  // parser instead of a tag-stripping regex (nested/malformed tags can survive
  // a single replace, which GitHub CodeQL flags as incomplete sanitization).
  function stripHtml(s) {
    if (s == null) return '';
    if (s.nodeType) return s.textContent || s.innerText || '';
    var doc = new DOMParser().parseFromString(String(s), 'text/html');
    return (doc.body && doc.body.textContent) || '';
  }

  // Parse French/European number string to number (space thousands, comma decimal).
  // Used so DataTables sorts numerically instead of by string.
  function parseFrenchNum(s) {
    if (s === '-' || s === '' || s == null) return NaN;
    s = stripHtml(s).trim();
    s = s.replace(/[\s\u00A0]/g, '');
    s = s.replace(/,(?=\d+$)/, '.');
    var n = parseFloat(s);
    return isNaN(n) ? NaN : n;
  }

  function applyDataTablesFrenchSort() {
    if (typeof $ === 'undefined' || !$.fn.dataTableExt || !$.fn.dataTableExt.type) return;
    var type = $.fn.dataTableExt.type;
    var order = type.order;
    if (!order) return;

    order['formatted-num-asc'] = function(a, b) {
      var na = parseFrenchNum(a), nb = parseFrenchNum(b);
      if (isNaN(na) && isNaN(nb)) return 0;
      if (isNaN(na)) return 1;
      if (isNaN(nb)) return -1;
      return na < nb ? -1 : na > nb ? 1 : 0;
    };
    order['formatted-num-desc'] = function(a, b) {
      var na = parseFrenchNum(a), nb = parseFrenchNum(b);
      if (isNaN(na) && isNaN(nb)) return 0;
      if (isNaN(na)) return 1;
      if (isNaN(nb)) return -1;
      return na > nb ? -1 : na < nb ? 1 : 0;
    };

    // Ensure columns that look like French numbers are detected as formatted-num (WET may detect as string).
    if (type.detect && Array.isArray(type.detect) && type.detect.indexOf(_frenchNumDetector) === -1) {
      type.detect.unshift(_frenchNumDetector);
    }
  }

  var frenchNumRe = /^\s*-?[\d\s\u00A0]+(,[\d]+)?\s*$/;
  function _frenchNumDetector(sData) {
    if (sData == null || sData === '') return null;
    var t = stripHtml(sData).trim();
    if (frenchNumRe.test(t)) return 'formatted-num';
    return null;
  }

  function initializeWetTables(root) {
    var $root = $(root || document);
    $root.find('table:not(.wb-tables)')
      .addClass('wb-tables table table-striped table-hover')
      .attr('data-wb-tables', '{"ordering" : true, "searching" : false, "paging" : false, "info" : false, "lengthChange" : false}');

    $root.find('.wb-tables').trigger('wb-init.wb-tables');
  }

  window.aqbatInitWetTables = initializeWetTables;

  // Listen for Shiny output updates
  $(document).on('shiny:value', function(event) {
    setTimeout(function() {
      initializeWetTables(document);
    }, 0);
  });

  // When WET table is ready, override DataTables sort so French numbers sort numerically.
  $(document).on("wb-ready.wb-tables", function(event) {
    applyDataTablesFrenchSort();
    var tbl = event.target;
    if (tbl && $.fn.DataTable) {
      try {
        var api = $(tbl).DataTable ? $(tbl).DataTable() : ($(tbl).dataTable && $(tbl).dataTable().api ? $(tbl).dataTable().api() : null);
        if (!api || !api.settings || !api.settings()[0]) throw new Error('no settings');
        {
          var s0 = api.settings()[0];
          var cols = s0.aoColumns, data = s0.aoData;
          for (var c = 0; c < cols.length; c++) {
            var cellVal = '';
            if (data && data[0]) {
              if (data[0]._aSortData && data[0]._aSortData[c] !== undefined) cellVal = data[0]._aSortData[c];
              else if (data[0].anCells && data[0].anCells[c]) cellVal = (data[0].anCells[c].textContent || data[0].anCells[c].innerText || '').trim();
            }
            if (stripHtml(cellVal).trim().match(frenchNumRe)) cols[c].sType = 'formatted-num';
          }
        }
      } catch (e) {}
    }
    $('.loader-container').hide();
    $(tbl).closest('.shiny-table').css('display', 'table');
  });

  // Accessible sort headers (ART-4420). The bundled WET (v4.0.30) makes each <th>
  // itself focusable and puts the sort instructions in its aria-label, so NVDA
  // repeats header info. Match current WET instead: a real <button> inside the
  // <th>, the header text as its name, the sort instructions in its title, and
  // the sort icon hidden from screen readers. DataTables re-sets aria-label on
  // every sort, so this runs on every draw. Sorting is still DataTables' own
  // click handler on the <th> (as in WET's demo); the button click bubbles up to it.
  // Resulting NVDA output matches the WET reference used by the ticket:
  // "Column N, clickable Browser button Browser: activate for ascending sort".
  function makeSortButtons(table) {
    $(table).find('thead th.sorting, thead th.sorting_asc, thead th.sorting_desc').each(function() {
      var $th = $(this);
      var instructions = $th.attr('aria-label');
      var $btn = $th.children('button.aqbat-sort-btn');

      if (!$btn.length) {
        $btn = $('<button type="button" class="aqbat-sort-btn"></button>');
        $btn.attr('aria-controls', $th.attr('aria-controls'));
        $btn.append($th.contents());
        $th.append($btn);
        // DataTables sorts on Enter keypress on the <th>. Enter on a button also
        // fires a click, which would sort twice, so stop the keypress here.
        $btn.on('keypress', function(ev) { ev.stopPropagation(); });
      }
      if (instructions) {
        // WET's French dictionary stores the sort text with an HTML entity
        // ("&#160;: activer pour tri ascendant") and DataTables copies it into
        // aria-label verbatim, so screen readers read "&#160;" aloud. Decode it.
        // Shiny also pads header text with spaces (" Year : activate..."), so
        // collapse whitespace, then put the colon back per language: "Year:" in
        // English, "Année :" (non-breaking space) in French.
        var colon = document.documentElement.lang === 'fr' ? ' :' : ':';
        $btn.attr('title', stripHtml(instructions).replace(/\s+/g, ' ').trim().replace(/ ?:/, colon));
      }
      $btn.find('.sorting-icons').attr('aria-hidden', 'true');
      $th.removeAttr('aria-label tabindex aria-controls');
    });
  }

  $(document).on('draw.dt', function(e) {
    makeSortButtons(e.target);
  });
});
