/*
 * Problem-audit quiz (pilot). No framework, no network calls.
 *
 * Reads the build-time payload from the JSON element with id "qz-data"
 * and renders into #qz-root. The reader's answers live only in this browser:
 * localStorage while the page is open, and a JSON file when they press
 * "Download results". Nothing is sent anywhere.
 *
 * The pure helpers (brier, summarise, answerRows, partBRows, candidateIssues,
 * buildResults) are exposed as globalThis.IBQuiz and unit-tested under V8
 * (tests/testthat/test-quiz-page.R); the DOM code below them is only run when
 * #qz-root exists.
 */
(function (global) {
  'use strict';

  var STORE_KEY = 'ib-problem-quiz-v1';
  var NS = {};

  /* ------------------------------------------------------------------ */
  /* Pure helpers                                                        */
  /* ------------------------------------------------------------------ */

  function mean(xs) {
    if (!xs.length) { return null; }
    var s = 0;
    xs.forEach(function (x) { s += x; });
    return s / xs.length;
  }

  function round(x, d) {
    if (x === null || x === undefined) { return null; }
    var f = Math.pow(10, d);
    return Math.round(x * f) / f;
  }

  // Brier score of one answer: the confidence in the chosen answer is the
  // forecast, "the answer is right" is the outcome (1 or 0). Lower is better.
  NS.brier = function (confidencePct, correct) {
    var p = confidencePct / 100;
    var o = correct ? 1 : 0;
    return (p - o) * (p - o);
  };
  NS.round = round;

  NS.answerRows = function (data, state) {
    var rows = [];
    data.questions.forEach(function (q, i) {
      var a = state.a[i];
      if (!a || !a.submitted) { return; }
      var correct = a.chosen === q.correct_index - 1;
      rows.push({
        id: q.id,
        tag: q.tag,
        difficulty: q.difficulty,
        gap: q.gap,
        prompt: q.prompt_text,
        options: q.options,
        chosen_index: a.chosen + 1,
        chosen_text: q.options[a.chosen],
        correct_index: q.correct_index,
        correct_text: q.options[q.correct_index - 1],
        correct: correct,
        confidence: a.confidence,
        confidence_touched: !!a.touched,
        brier: NS.brier(a.confidence, correct),
        ms: a.ms || 0,
        details_href: q.details_href
      });
    });
    return rows;
  };

  function aggregate(list) {
    return {
      n: list.length,
      correct: list.filter(function (r) { return r.correct; }).length,
      meanConfidence: mean(list.map(function (r) { return r.confidence; })),
      meanBrier: mean(list.map(function (r) { return r.brier; }))
    };
  }

  NS.summarise = function (rows, tags) {
    return {
      overall: aggregate(rows),
      byTag: tags.map(function (t) {
        var a = aggregate(rows.filter(function (r) { return r.tag === t; }));
        a.tag = t;
        return a;
      })
    };
  };

  NS.partBRows = function (data, state) {
    var rows = [];
    data.part_b.forEach(function (s, j) {
      var b = state.b[j];
      if (!b || !b.done) { return; }
      var cand = (typeof b.pick === 'number') ? s.candidates[b.pick] : null;
      var text = (b.text || '').trim();
      rows.push({
        id: s.id,
        phase: s.phase,
        title: s.title,
        picked: b.pick === 'own' ? 'own' : (cand ? 'candidate' : 'none'),
        candidate: cand ? { file: cand.file, line: cand.line, quote: cand.quote } : null,
        final_text: text,
        edited: cand ? text !== cand.quote : false,
        loaded_wording: !!b.loaded,
        loaded_words: b.loaded ? (b.loadedWords || '').trim() : '',
        ms: b.ms || 0
      });
    });
    return rows;
  };

  function clip(s, n) {
    s = String(s);
    return s.length > n ? s.slice(0, n - 1) + '\u2026' : s;
  }

  // Drafts of issues the reader may file. Nothing is filed by this page.
  NS.candidateIssues = function (data, state) {
    var low = data.meta.low_confidence_below;
    var end = data.meta.data_end || 'unknown';
    var out = [];
    NS.answerRows(data, state).forEach(function (r) {
      var kind = !r.correct ? 'wrong' : (r.confidence < low ? 'low-confidence' : null);
      if (!kind) { return; }
      var lines = [
        'Question (' + r.tag + ', ' + r.difficulty + '): ' + r.prompt,
        'Answer from the pipeline (data to ' + end + '): ' + r.correct_text,
        'I answered: ' + r.chosen_text + ' with ' + r.confidence + '% confidence.',
        'Where it is shown: ' + r.details_href,
        'Proposed change: make this answer easier to find or to check on the page.'
      ];
      out.push({
        key: 'A:' + r.id,
        kind: kind,
        title: 'Quiz A (' + kind + '): ' + clip(r.prompt, 90),
        body: lines.join('\n')
      });
    });
    NS.partBRows(data, state).forEach(function (r) {
      if (!(r.edited || r.picked === 'own' || r.loaded_wording)) { return; }
      var lines = [
        'Screen ' + r.id + ' (' + r.phase + '): ' + r.title,
        r.candidate ? 'Statement found at ' + r.candidate.file + ':' + r.candidate.line + ': ' + r.candidate.quote : 'No existing statement fitted.',
        'Proposed wording: ' + r.final_text
      ];
      if (r.loaded_wording) {
        lines.push('Wording flagged as loaded: ' + (r.loaded_words || '(not specified)'));
      }
      out.push({
        key: 'B:' + r.id,
        kind: 'wording',
        title: 'Quiz B ' + r.id + ': ' + clip(r.title + ' - ' + r.final_text, 90),
        body: lines.join('\n')
      });
    });
    return out;
  };

  NS.buildResults = function (data, state, nowIso) {
    var rows = NS.answerRows(data, state);
    var issues = NS.candidateIssues(data, state).map(function (c) {
      return { key: c.key, kind: c.kind, title: c.title, body: c.body, ticked: !!(state.ticked && state.ticked[c.key]) };
    });
    var s = NS.summarise(rows, data.meta.tags);
    return {
      schema: 'irishbuoys-problem-quiz',
      schema_version: 1,
      page_version: data.meta.version,
      data_end: data.meta.data_end,
      build_status: data.meta.status,
      started_at: state.startedAt || null,
      finished_at: nowIso,
      part_a: rows,
      part_a_summary: {
        answered: s.overall.n,
        correct: s.overall.correct,
        mean_confidence: round(s.overall.meanConfidence, 1),
        mean_brier: round(s.overall.meanBrier, 4),
        by_tag: s.byTag.map(function (t) {
          return { tag: t.tag, answered: t.n, correct: t.correct, mean_confidence: round(t.meanConfidence, 1), mean_brier: round(t.meanBrier, 4) };
        })
      },
      part_b: NS.partBRows(data, state),
      candidate_issues: issues
    };
  };

  global.IBQuiz = NS;

  /* ------------------------------------------------------------------ */
  /* DOM code (browser only)                                             */
  /* ------------------------------------------------------------------ */

  if (typeof document === 'undefined') { return; }

  function append(el, child) {
    if (child === null || child === undefined || child === false) { return; }
    if (Array.isArray(child)) { child.forEach(function (c) { append(el, c); }); return; }
    if (typeof child === 'string' || typeof child === 'number') { el.appendChild(document.createTextNode(String(child))); return; }
    el.appendChild(child);
  }

  // h(tag, props, ...children). The html prop is only ever given build-time escaped text.
  function h(tag, props) {
    var el = document.createElement(tag);
    props = props || {};
    Object.keys(props).forEach(function (k) {
      var v = props[k];
      if (v === null || v === undefined || v === false) { return; }
      if (k === 'class') { el.className = v; }
      else if (k === 'text') { el.textContent = v; }
      else if (k === 'html') { el.innerHTML = v; }
      else if (k.slice(0, 2) === 'on') { el.addEventListener(k.slice(2), v); }
      else { el.setAttribute(k, v === true ? '' : v); }
    });
    for (var i = 2; i < arguments.length; i++) { append(el, arguments[i]); }
    return el;
  }

  function init() {
    var rootEl = document.getElementById('qz-root');
    var dataEl = document.getElementById('qz-data');
    if (!rootEl || !dataEl) { return; }
    var data = JSON.parse(dataEl.textContent);
    var meta = data.meta;
    var nA = data.questions.length;
    var nB = data.part_b.length;
    var glossary = {};
    data.glossary.forEach(function (g) { glossary[g.key] = g; });

    /* ---- state ---- */
    function fresh() {
      var st = { v: 1, dataEnd: meta.data_end, nA: nA, stage: 'intro', ai: 0, bi: 0, startedAt: null, a: [], b: [], ticked: {} };
      for (var i = 0; i < nA; i++) { st.a.push({ chosen: null, confidence: 75, touched: false, submitted: false, ms: 0 }); }
      for (var j = 0; j < nB; j++) { st.b.push({ pick: null, text: '', loaded: false, loadedWords: '', done: false, ms: 0 }); }
      return st;
    }
    function load() {
      try {
        var raw = global.localStorage.getItem(STORE_KEY);
        if (!raw) { return null; }
        var st = JSON.parse(raw);
        // Answers change with the data, so a saved session for other data is dropped.
        if (st && st.v === 1 && st.dataEnd === meta.data_end && st.nA === nA && st.a.length === nA && st.b.length === nB) { return st; }
      } catch (e) { /* storage unavailable or corrupt: start fresh */ }
      return null;
    }
    function save() {
      try { global.localStorage.setItem(STORE_KEY, JSON.stringify(state)); } catch (e) { /* private mode */ }
    }
    var state = load() || fresh();
    var shownAt = Date.now();

    /* ---- pop-ups for glossary terms (hover/focus open, click sticks) ---- */
    var pop = h('span', { id: 'qz-popup', class: 'qz-popup', role: 'tooltip', hidden: true });
    var pinned = null;
    var current = null;
    var hideTimer = null;

    function popContent(g) {
      pop.textContent = '';
      pop.appendChild(h('strong', { text: g.term }));
      pop.appendChild(document.createTextNode(' (' + g.key + '). ' + g.definition + ' '));
      pop.appendChild(h('a', { href: g.link, target: '_blank', rel: 'noopener', text: 'Read more' }));
    }
    function place(btn) {
      var r = btn.getBoundingClientRect();
      var w = Math.min(340, global.innerWidth - 16);
      pop.style.width = w + 'px';
      var left = Math.max(8, Math.min(r.left, global.innerWidth - w - 8));
      var top = r.bottom + 6;
      pop.style.left = left + 'px';
      pop.style.top = top + 'px';
      var ph = pop.offsetHeight;
      if (top + ph > global.innerHeight - 8 && r.top - ph - 6 > 8) { pop.style.top = (r.top - ph - 6) + 'px'; }
    }
    function showPop(btn) {
      var g = glossary[btn.getAttribute('data-term')];
      if (!g) { return; }
      clearTimeout(hideTimer);
      if (current && current !== btn) { current.removeAttribute('aria-describedby'); }
      current = btn;
      popContent(g);
      btn.insertAdjacentElement('afterend', pop);
      pop.hidden = false;
      btn.setAttribute('aria-describedby', 'qz-popup');
      place(btn);
    }
    function hidePop() {
      pop.hidden = true;
      if (current) { current.removeAttribute('aria-describedby'); }
      current = null;
    }
    function unpin() {
      if (pinned) { pinned.setAttribute('aria-expanded', 'false'); pinned = null; }
    }
    function scheduleHide() {
      clearTimeout(hideTimer);
      hideTimer = setTimeout(function () { if (!pinned) { hidePop(); } }, 250);
    }
    function termOf(target) {
      return target && target.closest ? target.closest('.qz-term') : null;
    }
    document.addEventListener('mouseover', function (ev) {
      var t = termOf(ev.target);
      if (t && !pinned) { showPop(t); }
      else if (ev.target.closest && ev.target.closest('#qz-popup')) { clearTimeout(hideTimer); }
    });
    document.addEventListener('mouseout', function (ev) {
      if (termOf(ev.target) || (ev.target.closest && ev.target.closest('#qz-popup'))) { scheduleHide(); }
    });
    var restoringFocus = false;
    document.addEventListener('focusin', function (ev) {
      var t = termOf(ev.target);
      if (t && !pinned && !restoringFocus) { showPop(t); }
    });
    document.addEventListener('focusout', function (ev) {
      var t = termOf(ev.target);
      if (t && !pinned && !(ev.relatedTarget && pop.contains(ev.relatedTarget))) { scheduleHide(); }
    });
    document.addEventListener('click', function (ev) {
      var t = termOf(ev.target);
      if (t) {
        if (pinned === t) { unpin(); hidePop(); }
        else { unpin(); pinned = t; t.setAttribute('aria-expanded', 'true'); showPop(t); }
        return;
      }
      if (ev.target.closest && ev.target.closest('#qz-popup')) { return; }
      unpin(); hidePop();
    });
    document.addEventListener('keydown', function (ev) {
      if (ev.key === 'Escape' && !pop.hidden) {
        var back = current;
        unpin(); hidePop();
        // give focus back to the term without re-opening its pop-up
        restoringFocus = true;
        if (back) { back.focus(); }
        restoringFocus = false;
      }
    });
    global.addEventListener('resize', function () { if (current && !pop.hidden) { place(current); } });
    global.addEventListener('scroll', function () { if (current && !pop.hidden) { if (pinned) { place(current); } else { hidePop(); } } }, true);

    function termButton(key, label) {
      return h('button', { type: 'button', class: 'qz-term', 'data-term': key, 'aria-expanded': 'false', text: label });
    }

    /* ---- shared pieces ---- */
    function progressBar(n, total, label) {
      var pct = total ? Math.round(100 * n / total) : 0;
      return h('div', { class: 'qz-progress', role: 'progressbar', 'aria-valuemin': '0', 'aria-valuemax': String(total), 'aria-valuenow': String(n), 'aria-label': label },
        h('div', { class: 'qz-progress-track' }, h('div', { class: 'qz-progress-bar', style: 'width:' + pct + '%' })),
        h('span', { class: 'qz-progress-label', text: label }));
    }
    function button(label, onclick, cls, extra) {
      var props = { type: 'button', class: 'qz-btn' + (cls ? ' ' + cls : ''), text: label, onclick: onclick };
      if (extra) { Object.keys(extra).forEach(function (k) { props[k] = extra[k]; }); }
      return h('button', props);
    }
    function externalLink(href, text, label) {
      return h('a', { class: 'qz-details', href: href, target: '_blank', rel: 'noopener', text: text, 'aria-label': label || text });
    }
    function go(stage, patch) {
      state.stage = stage;
      if (patch) { Object.keys(patch).forEach(function (k) { state[k] = patch[k]; }); }
      save();
      render(true);
    }
    function pct1(x) { return x === null ? 'n/a' : (Math.round(x * 10) / 10) + '%'; }
    function num(x, d) { return x === null ? 'n/a' : String(NS.round(x, d)); }

    /* ---- intro ---- */
    function viewIntro() {
      var started = state.stage !== 'intro' || state.a.some(function (a) { return a.submitted; });
      var card = h('section', { class: 'qz-card', 'aria-labelledby': 'qz-intro-title' });
      card.appendChild(h('h2', { id: 'qz-intro-title', tabindex: '-1', 'data-focus': '', text: 'Do you know your project?' }));
      card.appendChild(h('p', { text: 'Part A has ' + nA + ' questions about what this project\u2019s own outputs say. Each answer is computed from the pipeline when the page is built, so it changes with the data. For each question you choose an answer and say how sure you are, from ' + meta.conf_min + '% to ' + meta.conf_max + '%.' }));
      card.appendChild(h('p', { text: 'Part B has ' + nB + ' screens that ask whether the project asks the right question, with statements taken from its own files for you to pick, edit or replace. It is not scored.' }));
      card.appendChild(h('p', { class: 'qz-note', text: 'Your answers stay in this browser. Nothing is sent anywhere. At the end you can tick the issues you want to file and download one results file. Data in this build run to ' + (meta.data_end || 'an unknown date') + '.' }));
      if (meta.status !== 'ok') {
        var why = (meta.skipped || []).map(function (s) { return s.id + ': ' + s.reason; }).join('; ');
        card.appendChild(h('p', { class: 'qz-warn', role: 'alert', text: 'This build is degraded: ' + nA + ' of ' + meta.n_expected + ' questions could be built today. ' + why }));
      }
      var row = h('p', { class: 'qz-actions' });
      if (nA === 0) {
        row.appendChild(h('span', { text: 'No questions could be built from the current data.' }));
      } else if (started) {
        row.appendChild(button('Resume where I left off', function () { go(state.stage === 'intro' ? 'a' : state.stage); }, 'qz-primary'));
        row.appendChild(button('Start over', restart));
      } else {
        row.appendChild(button('Start Part A', function () { state.startedAt = new Date().toISOString(); shownAt = Date.now(); go('a', { ai: 0 }); }, 'qz-primary'));
      }
      card.appendChild(row);
      return card;
    }

    function restart() {
      state = fresh();
      save();
      render(true);
    }

    /* ---- Part A question ---- */
    function viewQuestion(i) {
      var q = data.questions[i];
      var a = state.a[i];
      var answered = a.submitted;
      var titleId = 'qz-qt-' + i;
      var correctIdx = q.correct_index - 1;
      var card = h('section', { class: 'qz-card', 'aria-labelledby': titleId });
      card.appendChild(progressBar(i + (answered ? 1 : 0), nA, 'Part A, question ' + (i + 1) + ' of ' + nA));
      card.appendChild(h('p', { class: 'qz-badges' },
        h('span', { class: 'qz-badge', text: q.tag }),
        h('span', { class: 'qz-badge qz-diff-' + q.difficulty, text: q.difficulty })));
      card.appendChild(h('h2', { id: titleId, class: 'qz-prompt', tabindex: '-1', 'data-focus': answered ? null : '', html: q.prompt }));

      var group = h('div', { class: 'qz-options', role: 'radiogroup', 'aria-labelledby': titleId });
      var buttons = [];
      var submitBtn = null;
      var slider = null;
      var sliderOut = null;

      function paint() {
        buttons.forEach(function (b, k) {
          var on = a.chosen === k;
          b.setAttribute('aria-checked', on ? 'true' : 'false');
          b.tabIndex = (on || (a.chosen === null && k === 0)) ? 0 : -1;
          b.parentNode.classList.toggle('qz-selected', on);
        });
        if (submitBtn) { submitBtn.disabled = a.chosen === null; }
      }
      function select(k) {
        if (answered) { return; }
        a.chosen = k;
        paint();
        save();
      }

      q.options.forEach(function (opt, k) {
        var optBtn = h('button', { type: 'button', class: 'qz-option', role: 'radio', 'aria-checked': 'false', disabled: answered ? true : null },
          h('span', { class: 'qz-letter', 'aria-hidden': 'true', text: String.fromCharCode(65 + k) }),
          h('span', { text: opt }));
        var row = h('div', { class: 'qz-row' + (answered && k === correctIdx ? ' qz-correct' : '') + (answered && k === a.chosen && k !== correctIdx ? ' qz-wrong' : '') }, optBtn);
        if (answered) {
          if (q.option_values) { row.appendChild(h('span', { class: 'qz-value', text: q.option_values[k] })); }
          var link = externalLink(q.details_href, 'see details', 'see details for ' + opt + ' (opens in a new window)');
          // The row is clickable to choose an answer; following a link must never choose one.
          link.addEventListener('click', function (ev) { ev.stopPropagation(); });
          row.appendChild(link);
          if (k === a.chosen) { optBtn.setAttribute('aria-checked', 'true'); }
        } else {
          row.addEventListener('click', function () { select(k); });
        }
        buttons.push(optBtn);
        group.appendChild(row);
      });
      group.addEventListener('keydown', function (ev) {
        if (answered) { return; }
        var step = (ev.key === 'ArrowDown' || ev.key === 'ArrowRight') ? 1 : ((ev.key === 'ArrowUp' || ev.key === 'ArrowLeft') ? -1 : 0);
        if (!step) { return; }
        var cur = buttons.indexOf(ev.target.closest('.qz-option'));
        if (cur < 0) { return; }
        ev.preventDefault();
        var next = (cur + step + buttons.length) % buttons.length;
        select(next);
        buttons[next].focus();
      });
      card.appendChild(group);

      if (!answered) {
        var sid = 'qz-conf-' + i;
        slider = h('input', { type: 'range', id: sid, min: String(meta.conf_min), max: String(meta.conf_max), step: '5', value: String(a.confidence) });
        sliderOut = h('output', { for: sid, class: 'qz-conf-out', text: a.confidence + '%' });
        slider.addEventListener('input', function () {
          a.confidence = parseInt(slider.value, 10);
          a.touched = true;
          sliderOut.textContent = a.confidence + '%';
          save();
        });
        card.appendChild(h('div', { class: 'qz-conf' },
          h('label', { for: sid, text: 'How sure are you that your answer is right? (' + meta.conf_min + '% to ' + meta.conf_max + '%)' }),
          slider, sliderOut));
        submitBtn = button('Submit answer', function () {
          a.ms = (a.ms || 0) + (Date.now() - shownAt);
          a.submitted = true;
          save();
          render(true);
        }, 'qz-primary', { disabled: true });
        card.appendChild(h('p', { class: 'qz-actions' }, submitBtn));
        paint();
      } else {
        var correct = a.chosen === correctIdx;
        var b = NS.brier(a.confidence, correct);
        var fb = h('div', { class: 'qz-feedback ' + (correct ? 'qz-ok' : 'qz-no'), role: 'status', 'aria-live': 'polite' });
        fb.appendChild(h('h3', { tabindex: '-1', 'data-focus': '', text: correct ? 'Correct.' : 'Not quite. The answer is ' + q.options[correctIdx] + '.' }));
        fb.appendChild(h('p', null,
          'You said ' + a.confidence + '% sure. Your ', termButton('Brier', 'Brier score'),
          ' for this answer is ' + num(b, 3) + ' (lower is better; 0 is perfect).'));
        fb.appendChild(h('p', { html: q.explanation }));
        fb.appendChild(h('p', null, externalLink(q.details_href, 'Open ' + q.details_label + ' (new window)')));
        card.appendChild(fb);
        var last = i === nA - 1;
        card.appendChild(h('p', { class: 'qz-actions' }, button(last ? 'See Part A results' : 'Next question', function () {
          shownAt = Date.now();
          if (last) { go('asum'); } else { go('a', { ai: i + 1 }); }
        }, 'qz-primary')));
      }
      return card;
    }

    function sumTable(summary) {
      var head = h('tr', null,
        h('th', { scope: 'col', text: 'Tag' }),
        h('th', { scope: 'col', text: 'Answered' }),
        h('th', { scope: 'col', text: 'Correct' }),
        h('th', { scope: 'col', text: 'Mean confidence' }),
        h('th', { scope: 'col' }, termButton('Brier', 'Brier score')));
      var rows = summary.byTag.concat([Object.assign({ tag: 'All questions' }, summary.overall)]).map(function (t) {
        return h('tr', null,
          h('th', { scope: 'row', text: t.tag }),
          h('td', { text: String(t.n) }),
          h('td', { text: String(t.correct) }),
          h('td', { text: pct1(t.meanConfidence) }),
          h('td', { text: num(t.meanBrier, 3) }));
      });
      return h('table', { class: 'qz-table' },
        h('caption', { text: 'Part A results by tag (lower Brier score is better)' }),
        h('thead', null, head), h('tbody', null, rows));
    }

    function viewASummary() {
      var rows = NS.answerRows(data, state);
      var s = NS.summarise(rows, meta.tags);
      var card = h('section', { class: 'qz-card', 'aria-labelledby': 'qz-as-title' });
      card.appendChild(progressBar(nA, nA, 'Part A complete: ' + nA + ' of ' + nA));
      card.appendChild(h('h2', { id: 'qz-as-title', tabindex: '-1', 'data-focus': '', text: 'Part A: ' + s.overall.correct + ' of ' + s.overall.n + ' correct' }));
      card.appendChild(sumTable(s));
      card.appendChild(h('p', { class: 'qz-actions' },
        button('Continue to Part B', function () { shownAt = Date.now(); go('b', { bi: 0 }); }, 'qz-primary'),
        button('Start over', restart)));
      return card;
    }

    /* ---- Part B screen ---- */
    function viewScreen(j) {
      var s = data.part_b[j];
      var b = state.b[j];
      var titleId = 'qz-bt-' + j;
      var card = h('section', { class: 'qz-card', 'aria-labelledby': titleId });
      card.appendChild(progressBar(j, nB, 'Part B, screen ' + (j + 1) + ' of ' + nB));
      card.appendChild(h('p', { class: 'qz-badges' }, h('span', { class: 'qz-badge', text: s.phase })));
      card.appendChild(h('h2', { id: titleId, class: 'qz-prompt', tabindex: '-1', 'data-focus': '', text: s.id + ': ' + s.title }));
      card.appendChild(h('p', { class: 'qz-question', html: s.question }));
      card.appendChild(h('p', { class: 'qz-note', html: s.hint }));

      var group = h('div', { class: 'qz-options', role: 'radiogroup', 'aria-labelledby': titleId });
      var picks = [];
      var area = null;
      var nextBtn = null;
      function ready() {
        if (nextBtn) { nextBtn.disabled = !(b.pick !== null && (area.value || '').trim().length > 0); }
      }
      function paint() {
        picks.forEach(function (p) {
          var on = b.pick === p.key;
          p.btn.setAttribute('aria-checked', on ? 'true' : 'false');
          p.btn.tabIndex = (on || (b.pick === null && p.idx === 0)) ? 0 : -1;
          p.btn.parentNode.classList.toggle('qz-selected', on);
        });
        ready();
      }
      function choose(p) {
        var wasOwn = b.pick === 'own';
        b.pick = p.key;
        if (p.key === 'own') { if (!wasOwn) { area.value = ''; } }
        else { area.value = s.candidates[p.key].quote; }
        b.text = area.value;
        paint();
        save();
        if (p.key === 'own') { area.focus(); }
      }
      var options = s.candidates.map(function (c, k) { return { key: k, label: c.quote, cand: c }; });
      options.push({ key: 'own', label: 'None of these: I will write my own', cand: null });
      options.forEach(function (o, idx) {
        var btn = h('button', { type: 'button', class: 'qz-option', role: 'radio', 'aria-checked': 'false' },
          h('span', { class: 'qz-letter', 'aria-hidden': 'true', text: String.fromCharCode(65 + idx) }),
          h('span', { class: o.cand ? 'qz-quote' : null, text: o.label }));
        var row = h('div', { class: 'qz-row' }, btn);
        if (o.cand) {
          var link = externalLink(o.cand.href, o.cand.file + ':' + o.cand.line, 'open ' + o.cand.file + ' line ' + o.cand.line + ' (new window)');
          link.addEventListener('click', function (ev) { ev.stopPropagation(); });
          row.appendChild(link);
        }
        var p = { key: o.key, idx: idx, btn: btn };
        row.addEventListener('click', function () { choose(p); });
        picks.push(p);
        group.appendChild(row);
      });
      group.addEventListener('keydown', function (ev) {
        var step = (ev.key === 'ArrowDown' || ev.key === 'ArrowRight') ? 1 : ((ev.key === 'ArrowUp' || ev.key === 'ArrowLeft') ? -1 : 0);
        if (!step) { return; }
        var cur = picks.map(function (p) { return p.btn; }).indexOf(ev.target.closest('.qz-option'));
        if (cur < 0) { return; }
        ev.preventDefault();
        var next = (cur + step + picks.length) % picks.length;
        choose(picks[next]);
        picks[next].btn.focus();
      });
      if (s.candidates.length === 0) {
        card.appendChild(h('p', { class: 'qz-note', text: 'No statement in the project files matched this question. Write your own.' }));
      }
      card.appendChild(group);

      var aid = 'qz-ba-' + j;
      area = h('textarea', { id: aid, rows: '3', maxlength: '600', class: 'qz-area' });
      area.value = b.text || '';
      area.addEventListener('input', function () { b.text = area.value; ready(); save(); });
      card.appendChild(h('div', { class: 'qz-field' },
        h('label', { for: aid, text: 'Your statement (edit it freely, up to 600 characters)' }), area));

      var cid = 'qz-bl-' + j;
      var wid = 'qz-bw-' + j;
      var loadedBox = h('input', { type: 'checkbox', id: cid });
      loadedBox.checked = !!b.loaded;
      var words = h('input', { type: 'text', id: wid, class: 'qz-words', maxlength: '120' });
      words.value = b.loadedWords || '';
      words.disabled = !b.loaded;
      loadedBox.addEventListener('change', function () { b.loaded = loadedBox.checked; words.disabled = !b.loaded; save(); });
      words.addEventListener('input', function () { b.loadedWords = words.value; save(); });
      card.appendChild(h('div', { class: 'qz-field' },
        h('label', { for: cid }, loadedBox, ' This wording is loaded: a word in it leans toward one answer'),
        h('label', { for: wid, class: 'qz-sub', text: 'Which word or words?' }), words));

      var last = j === nB - 1;
      function advance(skip) {
        b.ms = (b.ms || 0) + (Date.now() - shownAt);
        b.done = true;
        if (skip) { b.pick = null; b.text = ''; b.loaded = false; b.loadedWords = ''; }
        shownAt = Date.now();
        if (last) { go('end'); } else { go('b', { bi: j + 1 }); }
      }
      nextBtn = button(last ? 'Finish' : 'Next screen', function () { advance(false); }, 'qz-primary', { disabled: true });
      card.appendChild(h('p', { class: 'qz-actions' }, nextBtn, button('Skip this screen', function () { advance(true); })));

      // restore a pick made earlier on this screen
      paint();
      return card;
    }

    /* ---- end screen ---- */
    function viewEnd() {
      var rows = NS.answerRows(data, state);
      var s = NS.summarise(rows, meta.tags);
      var issues = NS.candidateIssues(data, state);
      var card = h('section', { class: 'qz-card', 'aria-labelledby': 'qz-end-title' });
      card.appendChild(progressBar(nB, nB, 'Finished'));
      card.appendChild(h('h2', { id: 'qz-end-title', tabindex: '-1', 'data-focus': '', text: 'Results and candidate issues' }));
      card.appendChild(h('p', { text: 'Part A: ' + s.overall.correct + ' of ' + s.overall.n + ' correct.' }));
      card.appendChild(sumTable(s));
      card.appendChild(h('h3', { text: 'Candidate issues' }));
      if (issues.length === 0) {
        card.appendChild(h('p', { text: 'Nothing to file: every answer was right with confidence, and no wording was changed.' }));
      } else {
        card.appendChild(h('p', { class: 'qz-note', text: 'These are drafts for you to file yourself. Tick the ones worth filing; the ticks are saved in the results file. Nothing is filed by this page.' }));
        var list = h('ul', { class: 'qz-issues' });
        issues.forEach(function (c, n) {
          var id = 'qz-iss-' + n;
          var box = h('input', { type: 'checkbox', id: id });
          box.checked = !!state.ticked[c.key];
          box.addEventListener('change', function () { state.ticked[c.key] = box.checked; save(); });
          list.appendChild(h('li', null,
            h('label', { for: id }, box, ' ', h('strong', { text: c.title })),
            h('details', null, h('summary', { text: 'Draft text' }), h('pre', { class: 'qz-pre', text: c.body }))));
        });
        card.appendChild(list);
      }
      card.appendChild(h('p', { class: 'qz-actions' },
        button('Download results', download, 'qz-primary'),
        button('Back to Part A results', function () { go('asum'); }),
        button('Start over', restart)));
      return card;
    }

    function download() {
      var res = NS.buildResults(data, state, new Date().toISOString());
      var blob = new Blob([JSON.stringify(res, null, 2)], { type: 'application/json' });
      var url = global.URL.createObjectURL(blob);
      var stamp = res.finished_at.replace(/[:.]/g, '-');
      var a = h('a', { href: url, download: 'irishbuoys-problem-quiz-' + (meta.data_end || 'unknown') + '-' + stamp + '.json' });
      document.body.appendChild(a);
      a.click();
      a.remove();
      setTimeout(function () { global.URL.revokeObjectURL(url); }, 1000);
    }

    /* ---- render ---- */
    function render(moveFocus) {
      unpin();
      hidePop();
      rootEl.textContent = '';
      var view;
      if (state.stage === 'a') { view = viewQuestion(Math.min(state.ai, nA - 1)); }
      else if (state.stage === 'asum') { view = viewASummary(); }
      else if (state.stage === 'b') { view = viewScreen(Math.min(state.bi, nB - 1)); }
      else if (state.stage === 'end') { view = viewEnd(); }
      else { view = viewIntro(); }
      rootEl.appendChild(view);
      if (moveFocus) {
        var f = rootEl.querySelector('[data-focus]');
        if (f) { f.focus({ preventScroll: false }); }
      }
    }

    render(false);
  }

  if (document.readyState === 'loading') { document.addEventListener('DOMContentLoaded', init); }
  else { init(); }
})(typeof globalThis !== 'undefined' ? globalThis : this);
