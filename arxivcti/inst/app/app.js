/* arxivcti analyst interface: passes clicks on record elements to Shiny. */
window.arxivcti = {
  send: function (name, value) { Shiny.setInputValue(name, value, {priority: 'event'}); },
  open: function (key) { this.send('open_key', key); },
  openPub: function (key) { this.send('open_pub', key); },
  edit: function (el, field) { this.send('edit', {el: el, field: field}); },
  frag: function (id) { this.send('frag', id); },
  /* annotation tab: scroll the paper text to the paragraph of a quote */
  annGo: function (pos) {
    var p = document.querySelector('.ann-p[data-pos="' + pos + '"]');
    if (!p) return;
    p.scrollIntoView({behavior: 'smooth', block: 'center'});
    p.classList.add('flash');
    setTimeout(function () { p.classList.remove('flash'); }, 1600);
  },
  annSel: ''
};

/* annotation tab: the last selection in the paper text is kept; the "from
   selection" buttons copy it into a value or quote field */
function arxivctiShowSel() {
  var s = window.arxivcti.annSel;
  if (!s) return;
  $('.ann-sel').text('\u00ab' + (s.length > 90 ? s.slice(0, 89) + '\u2026' : s) + '\u00bb')
    .addClass('has');
}
$(document).on('mouseup keyup', '#ann_text', function () {
  var s = window.getSelection ? window.getSelection().toString() : '';
  s = s.replace(/\s+/g, ' ').trim();
  if (!s) return;
  window.arxivcti.annSel = s;
  arxivctiShowSel();
});
$(document).on('shiny:value', function (e) {
  if (e.name === 'ann_head') setTimeout(arxivctiShowSel, 0);
});
$(document).on('click', '.ann-take', function (e) {
  e.preventDefault();
  var s = window.arxivcti.annSel, el = document.getElementById($(this).data('target'));
  if (!s || !el) return;
  if (el.tagName === 'TEXTAREA' && el.value.trim()) el.value = el.value.trim() + '\n\n' + s;
  else el.value = s;
  $(el).trigger('change');
});

/* Enter in the search box: the text input reports its value with a delay,
   so the value is sent first and the button is pressed afterwards */
$(document).on('keydown', '#search_q', function (e) {
  if (e.key !== 'Enter') return;
  e.preventDefault();
  Shiny.setInputValue('search_q', this.value);
  setTimeout(function () { $('#search_go').click(); }, 50);
});

$(document).on('click', 'nav.toc a', function (e) {
  var t = document.getElementById(this.getAttribute('href').slice(1));
  if (t) { e.preventDefault(); t.scrollIntoView({behavior: 'smooth', block: 'start'}); }
});

/* a newly opened record starts at the top; a re-render after a correction does not */
var arxivctiToTop = false;
$(document).on('shiny:connected', function () {
  Shiny.addCustomMessageHandler('arxivcti-top', function (msg) { arxivctiToTop = true; });
});
$(document).on('shiny:value', function (e) {
  if (e.name !== 'record' || !arxivctiToTop) return;
  arxivctiToTop = false;
  setTimeout(function () {
    var r = document.getElementById('record');
    var main = r && r.closest('.main');
    if (main) main.scrollTop = 0;
    window.scrollTo(0, 0);
  }, 0);
});
