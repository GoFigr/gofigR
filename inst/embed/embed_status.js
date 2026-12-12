/* GoFigr: refreshes the review status shown under figures embedded in a report.
   The figure and the status as of publishing are plain HTML and need none of
   this. If the request below fails, they are left as they are. */
(function () {
  if (window.__gofigrEmbedStatus) { return; }
  window.__gofigrEmbedStatus = true;

  var STATUSES = {
    unchecked: {label: 'Unchecked', color: '#8c959f'},
    approved: {label: 'Approved', color: '#1a7f37'},
    revoked: {label: 'Approval revoked', color: '#cf222e'}
  };
  var TIMEOUT_MS = 4000;

  function part(el, name) { return el.querySelector('[data-gofigr-' + name + ']'); }

  function day(iso) {
    var date = new Date(iso);
    if (isNaN(date.getTime())) { return ''; }
    return date.toLocaleDateString(undefined, {day: 'numeric', month: 'short', year: 'numeric'});
  }

  function show(el, status, changedAt) {
    var when = status !== 'unchecked' && changedAt ? day(changedAt) : '';
    part(el, 'label').textContent = STATUSES[status].label;
    part(el, 'dot').style.background = STATUSES[status].color;
    part(el, 'detail').textContent = when ? 'on ' + when : '';
    el.setAttribute('data-gofigr-status', status);
    el.setAttribute('data-gofigr-live', 'ok');
  }

  /* An approval is the one status that can be withdrawn, so a stale
     "Approved" must not pass for a current one. */
  function unverified(el) {
    el.setAttribute('data-gofigr-live', 'failed');
    if (el.getAttribute('data-gofigr-status') === 'approved') {
      var detail = part(el, 'detail');
      detail.textContent = (detail.textContent ? detail.textContent + ' · ' : '') + 'not verified live';
    }
  }

  function refresh(el) {
    var url = el.getAttribute('data-gofigr-status-url');
    if (!url || !part(el, 'label') || !part(el, 'dot') || !part(el, 'detail')) { return; }
    if (!window.fetch) { unverified(el); return; }

    var controller = window.AbortController ? new AbortController() : null;
    var timer = setTimeout(function () { if (controller) { controller.abort(); } }, TIMEOUT_MS);
    fetch(url, {signal: controller ? controller.signal : undefined, credentials: 'omit', referrerPolicy: 'no-referrer'})
      .then(function (response) {
        if (!response.ok) { throw new Error('HTTP ' + response.status); }
        return response.json();
      })
      .then(function (data) {
        if (!data || !STATUSES[data.status]) { throw new Error('Unknown status'); }
        show(el, data.status, data.changed_at);
      })
      .catch(function () { unverified(el); })
      .then(function () { clearTimeout(timer); });
  }

  function run() {
    var figures = document.querySelectorAll('[data-gofigr-status-url]');
    for (var i = 0; i < figures.length; i++) {
      if (!figures[i].getAttribute('data-gofigr-live')) {
        figures[i].setAttribute('data-gofigr-live', 'pending');
        refresh(figures[i]);
      }
    }
  }

  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', run);
  } else {
    run();
  }
})();
