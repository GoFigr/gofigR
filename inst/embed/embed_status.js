/* GoFigr: brings figures embedded in a report up to date. It refreshes the
   review status shown under each figure and, for a figure with an interactive
   version, swaps that in for the static image once it has rendered. The static
   image and the status as of publishing are plain HTML and need none of this:
   whatever fails here, they are left as they are. */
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

  /* Interactive figures. The interactive version is a whole HTML document,
     kept as inert text next to the static image. It is loaded into a frame
     laid invisibly over the image, where it can fetch what it needs (e.g.
     the plotting library). Only when the document reports that it rendered
     is the image replaced, so a reader without a connection keeps the image. */
  function load(figure) {
    var source = figure.querySelector('script[data-gofigr-interactive]');
    var fallback = figure.querySelector('[data-gofigr-static]');
    if (!source || !fallback) { return; }

    var html;
    try { html = JSON.parse(source.textContent); } catch (e) { return; }
    if (typeof html !== 'string') { return; }

    var frame = document.createElement('iframe');
    /* No allow-same-origin: the document cannot reach into the report. */
    frame.setAttribute('sandbox', 'allow-scripts allow-popups allow-popups-to-escape-sandbox allow-downloads');
    frame.setAttribute('data-gofigr-frame', '');
    frame.setAttribute('title', fallback.getAttribute('alt') || 'Interactive figure');
    frame.style.cssText = 'position:absolute;top:0;left:0;width:100%;border:0;opacity:0;pointer-events:none;' +
      'height:' + Math.max(fallback.offsetHeight, 200) + 'px';
    figure.style.position = 'relative';
    figure.setAttribute('data-gofigr-interactive-state', 'loading');
    frame.srcdoc = html;
    fallback.parentNode.insertBefore(frame, fallback.nextSibling);
  }

  function activate(frame, height, width) {
    var figure = frame.parentNode;
    if (!figure || figure.getAttribute('data-gofigr-interactive-state') === 'ready') { return; }
    var fallback = figure.querySelector('[data-gofigr-static]');
    if (fallback) {
      /* The figure box is sized by the image; keep that width once the image is gone,
         or more if the interactive figure is wider. The box never outgrows the page:
         its max-width still applies. */
      figure.style.width = Math.max(fallback.getBoundingClientRect().width, width || 0) + 'px';
      fallback.style.display = 'none';
    }
    frame.style.cssText = 'display:block;width:100%;border:0;height:' + Math.max(height, 100) + 'px';
    figure.setAttribute('data-gofigr-interactive-state', 'ready');
  }

  function onMessage(event) {
    var data = event.data;
    if (!data || data.gofigr !== 'interactive-ready' || typeof data.height !== 'number') { return; }
    var frames = document.querySelectorAll('iframe[data-gofigr-frame]');
    for (var i = 0; i < frames.length; i++) {
      if (frames[i].contentWindow === event.source) {
        activate(frames[i], data.height, typeof data.width === 'number' ? data.width : 0);
      }
    }
  }

  function run() {
    var figures = document.querySelectorAll('[data-gofigr-status-url]');
    for (var i = 0; i < figures.length; i++) {
      if (!figures[i].getAttribute('data-gofigr-live')) {
        figures[i].setAttribute('data-gofigr-live', 'pending');
        refresh(figures[i]);
      }
    }

    window.addEventListener('message', onMessage);
    var sources = document.querySelectorAll('script[data-gofigr-interactive]');
    for (var j = 0; j < sources.length; j++) {
      var figure = sources[j].parentNode;
      if (figure && !figure.getAttribute('data-gofigr-interactive-state')) { load(figure); }
    }
  }

  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', run);
  } else {
    run();
  }
})();
