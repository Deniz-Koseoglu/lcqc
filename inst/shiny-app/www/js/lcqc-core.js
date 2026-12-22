/**
 * LCQC Core JavaScript
 *
 * Consolidated JavaScript for:
 * - Live-translated tooltip sync (works with shiny.i18n's use_js())
 * - Placeholder sync for inputs
 * - Custom Shiny message handlers
 * - Input help payload sync
 */
(function() {
  'use strict';

  // ============================================================
  // TOOLTIP AND PLACEHOLDER SYNC
  // ============================================================

  function syncTitleFromSource(labelEl) {
    try {
      var srcs = labelEl.querySelectorAll('.lcqc-tooltip-source');
      if (!srcs || !srcs.length) return;
      var txt = srcs[0].textContent || '';
      txt = txt.replace(/^\s+|\s+$/g, '');
      if (txt) labelEl.setAttribute('title', txt);
    } catch (e) { /* swallow */ }
  }

  function syncPlaceholderFromSource(inputEl) {
    try {
      var parent = inputEl.parentNode;
      if (!parent) return;
      var srcs = parent.querySelectorAll('.lcqc-placeholder-source');
      if (!srcs || !srcs.length) return;
      var txt = srcs[0].textContent || '';
      txt = txt.replace(/^\s+|\s+$/g, '');
      if (txt) inputEl.setAttribute('placeholder', txt);
    } catch (e) { /* swallow */ }
  }

  function syncAll() {
    var els = document.querySelectorAll('[data-has-tooltip="true"]');
    for (var i = 0; i < els.length; i++) syncTitleFromSource(els[i]);
    var inputs = document.querySelectorAll('input[data-has-placeholder-i18n="true"]');
    for (var i = 0; i < inputs.length; i++) syncPlaceholderFromSource(inputs[i]);
  }

  function syncFromMutation(target) {
    try {
      var node = target;
      for (var hops = 0; node && hops < 12; hops++) {
        if (node.nodeType === 1) {
          if (node.getAttribute && node.getAttribute('data-has-tooltip') === 'true') {
            syncTitleFromSource(node);
            return true;
          }
          if (node.classList && node.classList.contains('lcqc-placeholder-source')) {
            var parent = node.parentNode;
            if (parent) {
              var inps = parent.querySelectorAll('input[data-has-placeholder-i18n="true"]');
              for (var k = 0; k < inps.length; k++) syncPlaceholderFromSource(inps[k]);
            }
            return true;
          }
        }
        node = node.parentNode;
      }
    } catch (e) { /* swallow */ }
    return false;
  }

  // ============================================================
  // MUTATION OBSERVER SETUP
  // ============================================================

  function setupObserver() {
    try {
      if (!document.body) return false;
      var obs = new MutationObserver(function(mutations) {
        for (var i = 0; i < mutations.length; i++) {
          var m = mutations[i];
          if (m.type === 'characterData' || m.type === 'childList') {
            syncFromMutation(m.target);
            if (m.type === 'childList' && m.addedNodes) {
              for (var j = 0; j < m.addedNodes.length; j++) {
                var n = m.addedNodes[j];
                if (n.nodeType !== 1) continue;
                if (n.getAttribute && n.getAttribute('data-has-tooltip') === 'true') {
                  syncTitleFromSource(n);
                } else if (n.querySelectorAll) {
                  var inner = n.querySelectorAll('[data-has-tooltip="true"]');
                  for (var k = 0; k < inner.length; k++) syncTitleFromSource(inner[k]);
                }
                if (n.tagName === 'INPUT' && n.getAttribute && n.getAttribute('data-has-placeholder-i18n') === 'true') {
                  syncPlaceholderFromSource(n);
                } else if (n.querySelectorAll) {
                  var ph_in = n.querySelectorAll('input[data-has-placeholder-i18n="true"]');
                  for (var k2 = 0; k2 < ph_in.length; k2++) syncPlaceholderFromSource(ph_in[k2]);
                }
              }
            }
          }
        }
      });
      obs.observe(document.body, {
        childList: true, subtree: true, characterData: true
      });
      return true;
    } catch (e) { return false; }
  }

  // ============================================================
  // SHINY CUSTOM MESSAGE HANDLERS
  // ============================================================

  function setupHandler() {
    try {
      if (!window.Shiny || !Shiny.addCustomMessageHandler) return false;

      // Whether a chromatogram is loaded (see UNSAVED DATA below)
      Shiny.addCustomMessageHandler('lcqc_has_data', function(msg) {
        window.lcqcHasData = !!(msg && msg.has);
      });

      // Opening a saved analysis (utils/session_state.R).
      // lcqc_restore_ping: answers with input lcqc_restore_pong = the stage once
      // the page has settled: the updates of the stage applied and the server
      // idle (no 'shiny-busy') for 400 ms in a row (at most 60 s).
      Shiny.addCustomMessageHandler('lcqc_restore_ping', function(msg) {
        var quiet = 0, waited = 0;
        var timer = setInterval(function() {
          waited += 100;
          quiet = document.documentElement.classList.contains('shiny-busy') ? 0 : quiet + 100;
          if (quiet >= 400 || waited >= 60000) {
            clearInterval(timer);
            Shiny.setInputValue('lcqc_restore_pong', msg.stage, {priority: 'event'});
          }
        }, 100);
      });
      // lcqc_open_restore: the app holds data, so the analysis is opened in a
      // new session: load the page again with the token the server keeps it under
      // (not a reload: the data in the page are replaced on purpose).
      Shiny.addCustomMessageHandler('lcqc_open_restore', function(msg) {
        window.lcqcHasData = false;
        window.location.search = '?lcqc_restore=' + encodeURIComponent(msg.token);
      });
      // lcqc_restore_done: drop the one-time token from the address bar
      Shiny.addCustomMessageHandler('lcqc_restore_done', function(_msg) {
        try {
          if (window.location.search.indexOf('lcqc_restore=') >= 0) {
            window.history.replaceState(null, '', window.location.pathname);
          }
        } catch (e) {}
      });

      // Tooltip resync handler
      Shiny.addCustomMessageHandler('lcqc_resync_tooltips', function(_msg) {
        setTimeout(syncAll, 0);
        setTimeout(syncAll, 100);
        setTimeout(syncAll, 300);
      });

      // Navlist navigation handler
      // Shiny's navlistPanel uses data-tabsetid attribute rather than an element ID
      // to associate the nav pills with tab content. We need to look for elements
      // with that attribute to find the actual tab anchors.
      Shiny.addCustomMessageHandler('lcqc_navlist_goto', function(msg) {
        try {
          if (!msg || !msg.navlist_id || !msg.key) return;
          var navlistId = msg.navlist_id;

          // Try to find the nav element by data-tabsetid (navlistPanel structure)
          var $navContainer = $('ul[data-tabsetid="' + navlistId + '"]');

          // Fallback: try direct ID selector
          if (!$navContainer.length) {
            var sel = '#' + navlistId.replace(/[^a-zA-Z0-9_-]/g, '\\$&');
            $navContainer = $(sel);
          }

          if (!$navContainer.length) {
            console.warn('[lcqc_navlist_goto] Could not find navlist:', navlistId);
            return;
          }

          var anchors = $navContainer.find('a[data-toggle="tab"], a[data-bs-toggle="tab"]');
          if (!anchors.length) {
            anchors = $navContainer.find('li > a');
          }

          var $a = anchors.filter(function() {
            var $anchor = $(this);
            // Check for data-i18n element inside anchor
            if ($anchor.find('[data-i18n="' + msg.key + '"]').length) return true;
            // Check anchor text content
            if ($.trim($anchor.text()) === msg.key) return true;
            // Check data-value attribute
            var dv = $anchor.attr('data-value') || '';
            if (dv === msg.key) return true;
            // Parse data-value as HTML (shiny.i18n stores tag HTML in data-value)
            try {
              var $parsed = $('<div>').html(dv);
              if ($parsed.find('[data-i18n="' + msg.key + '"]').length) return true;
              if ($.trim($parsed.text()) === msg.key) return true;
            } catch (e) { /* swallow */ }
            return false;
          }).first();

          if ($a.length) {
            $a.tab('show');
          } else {
            console.warn('[lcqc_navlist_goto] Could not find tab for key:', msg.key);
            // Fallback: show last tab
            var $last = anchors.last();
            if ($last.length) $last.tab('show');
          }
        } catch (e) {
          console.error('[lcqc_navlist_goto] error:', e);
        }
      });

      // Tabset disabled toggle handler
      Shiny.addCustomMessageHandler('lcqc_toggle_tabset_disabled', function(msg) {
        try {
          if (!msg || !msg.id) return;
          var on = !!msg.disabled;
          var escId = msg.id.replace(/[^a-zA-Z0-9_-]/g, '\\$&');
          var $candidates = $('#' + escId);
          if (!$candidates.length) {
            $candidates = $('[data-tabsetid=' + JSON.stringify(msg.id) + ']');
          }
          if (!$candidates.length) return;

          var $links = $candidates.find('.nav-tabs > li > a, .nav > li > a')
            .add($candidates.filter('.nav-tabs, .nav').children('li').children('a'));

          // Only blocks the links (mouse and keyboard). Their greyed-out look comes from the
          // .lcqc-output-disabled rules in app.R, which the server sets on the same tabset.
          $links.each(function() {
            var a = this;
            if (on) {
              a.style.setProperty('pointer-events', 'none', 'important');
              a.setAttribute('aria-disabled', 'true');
              a.setAttribute('tabindex', '-1');
            } else {
              a.style.removeProperty('pointer-events');
              a.removeAttribute('aria-disabled');
              a.removeAttribute('tabindex');
            }
          });
        } catch (e) {
          console.error('[lcqc_toggle_tabset_disabled] error:', e);
        }
      });

      // Manual peak filtering modal handlers
      // Handler for Select All / Deselect All buttons
      Shiny.addCustomMessageHandler('lcqc_pf_set_all', function(checked) {
        if (typeof window.lcqcPfSetAll === 'function') {
          window.lcqcPfSetAll(checked);
        }
      });

      // Handler for including specific peaks (used by RT Range Include)
      Shiny.addCustomMessageHandler('lcqc_pf_include_peaks', function(peakIds) {
        // Convert R's data to a proper JS array of integers
        var ids = [];
        if (Array.isArray(peakIds)) {
          ids = peakIds.map(function(x) { return parseInt(x, 10); });
        } else if (typeof peakIds === 'object' && peakIds !== null) {
          Object.keys(peakIds).forEach(function(k) {
            ids.push(parseInt(peakIds[k], 10));
          });
        } else if (typeof peakIds === 'number') {
          ids = [parseInt(peakIds, 10)];
        }

        if (ids.length === 0) return;

        // Use the modal's function if available
        if (typeof window.lcqcPfCheckOnlyPeaks === 'function') {
          window.lcqcPfCheckOnlyPeaks(ids);
          return;
        }

        // Fallback: directly manipulate checkboxes
        var boxes = document.querySelectorAll('.modal .pf-include-checkbox');
        boxes.forEach(function(b) {
          var peakId = parseInt(b.getAttribute('data-peak'), 10);
          b.checked = ids.indexOf(peakId) >= 0;
        });

        // Trigger gather
        if (boxes.length > 0) {
          var evt = new Event('change', { bubbles: true });
          boxes[0].dispatchEvent(evt);
        }
      });

      // Handler for excluding specific peaks (used by unified Exclude button)
      Shiny.addCustomMessageHandler('lcqc_pf_exclude_peaks', function(peakIds) {
        // Convert R's data to a proper JS array of integers
        var ids = [];
        if (Array.isArray(peakIds)) {
          ids = peakIds.map(function(x) { return parseInt(x, 10); });
        } else if (typeof peakIds === 'object' && peakIds !== null) {
          // R might send as object with numeric keys
          Object.keys(peakIds).forEach(function(k) {
            ids.push(parseInt(peakIds[k], 10));
          });
        } else if (typeof peakIds === 'number') {
          ids = [parseInt(peakIds, 10)];
        }

        if (ids.length === 0) return;

        // Use the modal's function if available (preferred)
        if (typeof window.lcqcPfUncheckPeaks === 'function') {
          window.lcqcPfUncheckPeaks(ids);
          return;
        }

        // Fallback: directly manipulate checkboxes
        var boxes = document.querySelectorAll('.modal .pf-include-checkbox');
        var changed = false;
        boxes.forEach(function(b) {
          var peakId = parseInt(b.getAttribute('data-peak'), 10);
          if (ids.indexOf(peakId) >= 0) {
            b.checked = false;
            changed = true;
          }
        });

        // Trigger gather to update the Shiny input
        if (changed && boxes.length > 0) {
          var evt = new Event('change', { bubbles: true });
          boxes[0].dispatchEvent(evt);
        }
      });

      return true;
    } catch (e) { return false; }
  }

  // ============================================================
  // INPUT HELP PAYLOAD SYNC
  // ============================================================

  function mountInputHelpPayloadSync() {
    var $ = window.jQuery || window.$;
    if (!$) return;

    function syncOne(payloadEl) {
      try {
        var iconEl = payloadEl.parentElement;
        if (!iconEl || !iconEl.classList.contains('input-help-icon')) return;
        var $content = $(payloadEl).find('.lcqc-input-help-content-i18n').first();
        if ($content.length) {
          iconEl.setAttribute('data-modal-content', $content.text());
        }
        var $title = $(payloadEl).find('.lcqc-input-help-title-i18n').first();
        if ($title.length) {
          iconEl.setAttribute('data-modal-title', $title.text());
        }
        var $btn = $(payloadEl).find('.lcqc-input-help-button-i18n').first();
        if ($btn.length) {
          iconEl.setAttribute('data-modal-label', $btn.text());
        }
      } catch (e) { /* swallow */ }
    }

    function syncAllPayloads() {
      document.querySelectorAll('.lcqc-input-help-payload').forEach(syncOne);
    }

    syncAllPayloads();
    setTimeout(syncAllPayloads, 200);
    setTimeout(syncAllPayloads, 500);

    var obs = new MutationObserver(function(muts) {
      var seen = new Set();
      muts.forEach(function(m) {
        var n = m.target;
        while (n && n.nodeType === 1) {
          if (n.classList && n.classList.contains('lcqc-input-help-payload')) {
            if (!seen.has(n)) { seen.add(n); syncOne(n); }
            break;
          }
          n = n.parentElement;
        }
      });
    });
    obs.observe(document.body, {
      childList: true, subtree: true, characterData: true
    });
  }

  // ============================================================
  // INITIALIZATION
  // ============================================================

  function runWhenDOMReady(fn) {
    if (document.body) { fn(); }
    else { document.addEventListener('DOMContentLoaded', fn); }
  }

  function tryRegisterHandler() {
    if (setupHandler()) return;
    var tries = 0;
    var iv = setInterval(function() {
      tries++;
      if (setupHandler() || tries > 50) clearInterval(iv);
    }, 100);
  }

  runWhenDOMReady(function() {
    setupObserver();
    setTimeout(syncAll, 0);
    setTimeout(syncAll, 250);
    mountInputHelpPayloadSync();
  });

  runWhenDOMReady(function() {
    if (window.jQuery || window.$) {
      (window.jQuery || window.$)(document).on('shiny:sessioninitialized', function() {
        setupHandler();
        setTimeout(syncAll, 100);
      });
    }
    tryRegisterHandler();
  });

  // ============================================================
  // UNSAVED DATA
  // ============================================================
  // window.lcqcHasData is true while a chromatogram is loaded (message
  // 'lcqc_has_data' from the server). A web browser then asks before a
  // reload (F5) or closing the tab discards the data and all results.
  // Not asked: in the desktop window (WebView2), which asks by itself when
  // it is closed (it reads window.lcqcHasData), and when the connection to
  // the app has already ended (nothing is left to keep).
  window.lcqcHasData = false;
  window.addEventListener('beforeunload', function(e) {
    if (window.lcqcHasData !== true) return;
    if (window.chrome && window.chrome.webview) return;
    if (window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected && !Shiny.shinyapp.isConnected()) return;
    e.preventDefault();
    e.returnValue = '';  // (the browser shows its own question; the text cannot be chosen)
    return '';
  });

  // ============================================================
  // REVEAL-ON-LOAD
  // ============================================================
  // Elements marked .lcqc-reveal-onload (e.g. the File Data Import sidebar)
  // are hidden (style.css) while <html> has the class lcqc-reveal-pending,
  // and are revealed together once Shiny finishes the initial render burst,
  // so the many uiOutput-backed inputs don't pop in one-by-one. The class is
  // set here, so without this script nothing is ever hidden. The first
  // `shiny:idle` fires after the initial outputs are flushed and rendered; a
  // timeout fallback guarantees the reveal even if that event is missed.
  // Revealing is idempotent, so language switches (which re-fire idle) never
  // re-hide anything.
  document.documentElement.classList.add('lcqc-reveal-pending');
  function lcqcRevealOnLoad() {
    document.documentElement.classList.remove('lcqc-reveal-pending');
    if (document.body) document.body.classList.add('lcqc-first-idle');
  }
  runWhenDOMReady(function() {
    var jq = window.jQuery || window.$;
    if (jq) { jq(document).one('shiny:idle', lcqcRevealOnLoad); }
    setTimeout(lcqcRevealOnLoad, 2000);
  });

  // Export for potential external use
  window.LCQC = window.LCQC || {};
  window.LCQC.syncAll = syncAll;

})();
