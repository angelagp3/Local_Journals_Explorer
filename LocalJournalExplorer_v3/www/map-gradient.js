(function () {
  'use strict';
  function update(input, send) {
    var holder = input.closest('.map-percent-control');
    if (!holder) return;
    var selected = holder.querySelector('.map-range-selected');
    if (selected) selected.textContent = input.value + '%';
    var marker = holder.querySelector('.map-gradient-marker');
    if (marker) {
      var value = Math.max(0, Math.min(100, Number(input.value) || 0));
      marker.style.left = 'calc(' + value + '% + ' + (11 - value * 0.22) + 'px)';
    }
    if (send && window.Shiny && typeof window.Shiny.setInputValue === 'function') {
      window.Shiny.setInputValue(input.id, Number(input.value), {priority: 'event'});
    }
  }
  function initialize() {
    document.querySelectorAll('.map-gradient-range').forEach(function (input) {
      update(input, true);
    });
  }
  document.addEventListener('input', function (event) {
    if (event.target.matches('.map-gradient-range')) update(event.target, false);
  });
  document.addEventListener('change', function (event) {
    if (event.target.matches('.map-gradient-range')) update(event.target, true);
  });
  if (window.jQuery) {
    window.jQuery(document).on('shiny:connected', function () {
      registerReset();
      initialize();
    });
  }
  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', initialize);
  } else {
    initialize();
  }
  function registerReset() {
    if (!window.Shiny || !window.Shiny.addCustomMessageHandler) return;
    window.Shiny.addCustomMessageHandler('lj_map_range_reset', function (message) {
      (message.ids || []).forEach(function (id) {
        var input = document.getElementById(id);
        if (input) {
          input.value = '0';
          update(input, true);
        }
      });
    });
  }
  registerReset();
}());
