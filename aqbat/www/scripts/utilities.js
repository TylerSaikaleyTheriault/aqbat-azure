const setUrlParam = (param) => {
  let url = new URL(window.location.href);
  url.searchParams.set('tab', param);
  window.history.pushState({}, '', url);
}

$(document).ready(function () {
  // remove tabindex from tab panels
  function updateTabIndex() {
    const tabPanels = document.querySelectorAll('.tab-pane');
    tabPanels.forEach(panel => {
      if (panel.getAttribute('tabindex') !== '-1') {
        panel.setAttribute('tabindex', '-1');
      }
    });
  }

  // Use MutationObserver to keep tabindex at -1 for tab panes, preventing any JS from resetting it to 0
  const tabObserver = new MutationObserver((mutations) => {
    mutations.forEach((mutation) => {
      if (mutation.type === 'attributes' && mutation.attributeName === 'tabindex') {
        if (mutation.target.classList.contains('tab-pane') && mutation.target.getAttribute('tabindex') !== '-1') {
          mutation.target.setAttribute('tabindex', '-1');
        }
      } else if (mutation.type === 'childList') {
        mutation.addedNodes.forEach(node => {
          if (node.nodeType === 1) {
            if (node.classList.contains('tab-pane')) {
              node.setAttribute('tabindex', '-1');
            }
            node.querySelectorAll('.tab-pane').forEach(panel => {
              panel.setAttribute('tabindex', '-1');
            });
          }
        });
      }
    });
  });

  // Start observing as early as possible
  tabObserver.observe(document.body, {
    attributes: true,
    childList: true,
    subtree: true,
    attributeFilter: ['tabindex']
  });

  // Perform an immediate check
  updateTabIndex();

  // change background color for nav bar if on French version
  if (window.location.href.includes("sante") || window.location.toString().includes("fr")) {
    document.styleSheets[0].insertRule(
      "html { background: linear-gradient(#f5f5f5 105.5px, white 100px) !important; }",
      document.styleSheets[0].cssRules.length
    );
  }


  function loadScript(src) {
    return new Promise(function (resolve, reject) {
      var script = document.createElement('script');
      script.src = src;
      script.async = true;
      script.onload = resolve;
      script.onerror = function () {
        reject(new Error('Failed to load ' + src));
      };
      document.head.appendChild(script);
    });
  }

  // Add the content hash set by app.R (window.aqbatAssetVersions) so browsers
  // fetch a new copy after each deploy instead of reusing a cached one.
  function versionedUrl(path) {
    var versions = window.aqbatAssetVersions || {};
    return versions[path] ? path + '?v=' + versions[path] : path;
  }

  function loadWetBoew() {
    if (window.aqbatWetBoewLoadStarted) return;
    window.aqbatWetBoewLoadStarted = true;

    // wet-boew.min.js is left unversioned: it's a fixed vendor file, and WET
    // works out its own base path from this script's URL.
    loadScript('scripts/wet-boew.min.js')
      .then(function () {
        return loadScript(versionedUrl('scripts/wet-table.js'));
      })
      .then(function () {
        if (!window.wb) {
          throw new Error('WET-BOEW did not initialize');
        }
        if (typeof window.aqbatInitWetTables === 'function') {
          window.aqbatInitWetTables(document);
        }
      })
      .catch(function (error) {
        console.error('WET-BOEW enhancements could not be loaded:', error);
      });
  }

  // Get language from #aqbat, or fall back to URL (sante/fr = French) if not set yet
  const currentLang = $('#aqbat').attr('lang') || (window.location.href.includes('sante') || window.location.toString().includes('fr') ? 'fr' : 'en');

  $(document).on('wb-ready.wb', function () {
    $('#full-screen').trigger('open.wb-overlay');
  });
  if (document.readyState === 'complete') {
    loadWetBoew();
  } else {
    window.addEventListener('load', loadWetBoew, { once: true });
  }

  // console.log(currentLang);

  // Bind click events to elements with class 'internal-link'
  $(document).on('click', '.internal-link', function (e) {
    e.preventDefault(); // Prevent the default action
    const target = $(this).data('target'); // Use .data() to get the data-target attribute
    if (target) {
      // setUrlParam(target);
      Shiny.setInputValue('internal_link_clicked', target, { priority: 'event' }); // Set Shiny input value with the target tab
    }
  });

  // REMOVE ARIA-LABEL FROM ICONS
  function removeAriaLabel() {
    $('.fa-download').removeAttr('aria-label');
  }
  // Call the function to execute it
  removeAriaLabel();

  // CHANGE BROWSE TO UPLOAD
  $('.btn-file').each(function () {
    $(this).contents().first().replaceWith(currentLang === "en" ? 'Upload' : "Télécharger");

    // Add a focus event listener to prevent scrolling when focused
    $(this).on('focus', function (event) {
      event.target.scrollIntoView({ block: 'nearest', inline: 'nearest', behavior: 'smooth' });
    });
  });

  // Change placeholder text
  $('.form-control').each(function () {
    $(this).attr('placeholder', currentLang === 'en' ? 'No file selected' : 'Aucun fichier sélectionné');
  });

  // Use jQuery to select all spans with class 'scroll-link'
  $('.scroll-link').on('click', function (event) {
    $(this).addClass('clicked');
    event.preventDefault(); // Prevent any default behavior, just in case
    // Get the target ID from the 'data-link' attribute
    var targetId = $(this).attr('data-link'); // No need to remove the '#' since it's just the ID
    var targetElement = document.getElementById(targetId);

    if (targetElement) {
      targetElement.scrollIntoView({ behavior: 'auto' });
    } else {
      console.log('Target element not found for ID:', targetId);
    }
  });

  // MODAL SCROLL LOGIC
  $(document).on('shown.bs.modal', '.modal', function (event) {
    const modalElement = event.target;
    if (modalElement) {
      // Calculate the modal's position relative to the top of the iframe document
      const rect = modalElement.getBoundingClientRect();
      const scrollTop = window.scrollY || document.documentElement.scrollTop;
      const relativeTop = rect.top + scrollTop;

      const scrollPosition = {
        type: 'scroll',
        top: relativeTop,
        left: window.scrollX || document.documentElement.scrollLeft,
        isModal: true // Flag to indicate this is a modal being shown
      };
      // Send the position to the parent window
      window.parent.postMessage(scrollPosition, '*');
    }
  });

  $(document).on('shiny:connected', function () {
    window.onerror = function (message, source, lineno, colno, error) {
      Shiny.onInputChange('jsError', { message: message, source: source });
      return true;
    }
    setCitationLang();
  });

  $('input[type="file"]').css({
    top: '0'
  });

  // remove all placeholder text for all inputs
  $('input').attr('placeholder', '');

  // disconnection alert
  $(document).off('shiny:disconnected').on('shiny:disconnected', function (e) {
    // show disconnection warning modal
    $('#disconnect-warning-centred-popup-modal').modal('show');
    $('#disconnect-message').removeClass('hidden');
  });

  // Ensure citation links are read in the correct language by screen readers (set lang from class so it survives any sanitization)
  function setCitationLang() {
    document.querySelectorAll('.cite-lang-en').forEach(function (el) { el.setAttribute('lang', 'en'); });
    document.querySelectorAll('.cite-lang-fr').forEach(function (el) { el.setAttribute('lang', 'fr'); });
  }
  setCitationLang();

  document.addEventListener('DOMContentLoaded', function () {
    updateTabIndex(); // Initial check again on DOMContentLoaded
    setCitationLang();

    // Listen for tab change events and update tabindex manually just in case
    const tabLinks = document.querySelectorAll('a[data-toggle=\"tab\"]');
    tabLinks.forEach(link => {
      link.addEventListener('shown.bs.tab', function () {
        updateTabIndex();
        setCitationLang();
      });
    });
  });

  // --- Loading indicators management ---
  $(document).on('shiny:outputinvalidated', function (event) {
    // Show loader and hide the element currently recalculating
    var $target = $(event.target);
    $target.hide();
    // Use .closest() to reliably find the container, bypassing any wrappers added by wet-boew
    $target.closest('.section, [class*="col-"]').find('.aqbat-loader-container').show();
  });

  $(document).on('shiny:value', function (event) {
    // Hide loader and show the recalculated element
    // setTimeout 0 ensures this runs after Shiny's rendering but before user interaction
    setTimeout(function () {
      var $target = $(event.target);
      $target.show();
      $target.closest('.section, [class*="col-"]').find('.aqbat-loader-container').hide();
    }, 0);
  });

  if (currentLang === 'en') {
    $('#download_aqbat_appendix_en').show();
    $('#download_aqbat_appendix_fr').hide();
  } else if (currentLang === 'fr') {
    $('#download_aqbat_appendix_fr').show();
    $('#download_aqbat_appendix_en').hide();
  }
});