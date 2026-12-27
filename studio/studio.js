(function () {
  'use strict';

  const $ = (id) => document.getElementById(id);
  const $$ = (selector) => Array.from(document.querySelectorAll(selector));
  const strings = globalThis.UtsuroiLocale;
  const Engine = globalThis.Utsuroi;
  const S = globalThis.UtsuroiSpatial;
  const Render = globalThis.UtsuroiRender;
  const Film = globalThis.UtsuroiFilm;
  const query = new URLSearchParams(location.search);
  const formNames = ['helix', 'bloom', 'torus', 'orbit'];
  let lang = query.get('lang') || readLanguage() || navigator.language;
  lang = lang.toLowerCase().startsWith('ja') ? 'ja' : 'en';

  function readLanguage() {
    try { return localStorage.getItem('utsuroi-language'); }
    catch { return null; }
  }

  function tr(key, args = {}) {
    const pair = strings?.[key];
    return (pair ? pair[lang === 'ja' ? 1 : 0] : key).replace(/\{(\w+)\}/g, (_, name) => args[name] ?? '');
  }

  function fail(key) {
    $('view-message').textContent = tr(key);
    $('view-message').hidden = false;
    for (const button of $$('button')) button.disabled = true;
  }

  if (!Engine || !S || !Render || !Film || !strings) { fail('noSampler'); return; }
  if (!$('scene').getContext('2d')) { fail('noCanvas'); return; }

  const dive = query.get('study') === 'dive';
  const petals = query.get('study') === 'petals';
  const initialForm = (dive || petals) ? 'bloom' : formNames.includes(query.get('form')) ? query.get('form') : 'helix';
  const petalScore = () => Engine.validate({ ...Engine.preset('bloom'), strands: 10000, beads: 6, core: 0.036 });
  const initialScore = petals ? petalScore() : Engine.preset(initialForm);
  const presets = new Map(formNames.map((name) => [name, Engine.preset(name)]));
  let model = { score: initialScore, reference: initialScore, runner: S.createRunner(initialScore), runnerEdited: false };
  if (dive) {
    const requested = Number(query.get('entry') ?? '0.28');
    const entry = requested >= 0 && requested <= 1 ? requested : 0.28;
    model.runner = S.pathFromJson({radius:.47,waypoints:[
      {beat:entry, position:[3.65,4,.1]}, {beat:entry+1.5, position:[3.65,-4,.1]}
    ]});
    model.runnerEdited = true;
  }
  const view = {
    beat: 0, playing: !matchMedia('(prefers-reduced-motion: reduce)').matches,
    mode: 'loop', speed: 1, camera: S.homeCamera(initialForm),
    compare: false, split: 0.5, grid: true, trails: true, trailLength: 0.20,
    runner: false, runnerVisited: false, selected: null, hover: null, solo: false, tab: 'shape',
  };
  const past = [];
  const future = [];
  const fields = [];
  let waypointInputs = [];
  let editSource = null;
  let status = { key: 'ready', args: {}, tone: '' };
  let dirty = true;
  let lastDraw = null;
  let mainDraw = null;
  let frameTime = 0;
  let lastStats = '';
  let scan = null;
  let entryResult = null;
  let scanToken = 0;
  let entryToken = 0;
  let scanTimer;
  let entryTimer;
  let phaseDirty = true;
  const visibleSurfaces = { scene: true, mobile: false };

  const mark = () => { dirty = true; };
  const on = (id, event, listener, options) => $(id).addEventListener(event, listener, options);
  const nformat = (n, precision = 2) => Number.isFinite(n) ? n.toFixed(precision) : '—';
  const displayNumber = (n) => Number.isFinite(n) ? Number(n.toPrecision(8)).toString() : '—';

  function setStatus(key, args = {}, tone = '') {
    status = { key, args, tone };
    renderStatus();
  }

  function renderStatus() {
    const { formName } = status.args;
    $('status').textContent = tr(status.key, formName ? { ...status.args, form: tr(formName) } : status.args);
    $('status').dataset.tone = status.tone;
  }

  function applyTranslations() {
    document.documentElement.lang = lang;
    for (const node of $$('[data-text]')) node.textContent = tr(node.dataset.text);
    for (const node of $$('[data-label]')) node.setAttribute('aria-label', tr(node.dataset.label));
    for (const node of $$('[data-title]')) node.title = tr(node.dataset.title);
    $('language').textContent = lang === 'ja' ? 'EN' : '日本語';
    if (matchMedia('(pointer: coarse)').matches) $('camera-tip').textContent = tr('cameraTouch');
    const keys = [
      ['Space', 'helpSpace'], ['← / →', 'helpStep'], ['← ↑ ↓ →', 'helpOrbit'], ['+ / −', 'helpZoom'],
      ['R', 'helpFrame'], ['C', 'helpCompare'], ['T', 'helpTrails'], ['G', 'helpGrid'],
      ['Ctrl / ⌘ + Z, ⇧Z', 'helpUndo'], ['Esc', 'helpEscape'],
    ];
    $('shortcut-list').replaceChildren(...keys.flatMap(([key, meaning]) => {
      const dt = document.createElement('dt');
      const dd = document.createElement('dd');
      dt.textContent = key;
      dd.textContent = tr(meaning);
      return [dt, dd];
    }));
    lastStats = '';
    renderStatus();
    syncControls();
    mark();
  }

  function timelineWindow() {
    if (view.mode === 'run') return [model.runner.entry, S.endBeat(model.runner)];
    return [0, model.score.period];
  }

  function showPlayState() {
    const key = view.playing ? 'pause' : 'play';
    $('play').setAttribute('aria-pressed', String(view.playing));
    $('play').setAttribute('aria-label', tr(key));
    $('play').title = tr(key);
    $('play-run').textContent = tr(view.mode === 'run' ? 'loop' : 'playRun');
  }

  function updateTimeMarks() {
    const [start, end] = timelineWindow();
    $('scrub').min = start;
    $('scrub').max = end;
    $('scrub').disabled = start === end;
    $('time-marks').replaceChildren(...Array.from({ length: 9 }, (_, index) => {
      const tick = document.createElement('span');
      const time = S.mix(start, end, index / 8);
      tick.textContent = displayNumber(Number(time.toPrecision(5)));
      return tick;
    }));
    $('time-total').textContent = `/ ${nformat(end)}`;
  }

  function setPlaying(playing) {
    const [start, end] = timelineWindow();
    if (playing && view.beat >= end) view.beat = start;
    view.playing = playing && start < end;
    showPlayState();
    mark();
  }

  function showEntryReading() {
    const result = entryResult;
    $('clearance-value').textContent = result ? `≈ ${result.gap >= 0 ? '+' : ''}${nformat(result.gap, 3)} m` : '—';
    $('clearance-value').dataset.state = result ? (result.gap > 0 ? 'clear' : 'contact') : '';
    $('clearance-value').title = result ? tr('probeCaption', { entry: nformat(model.runner.entry), beat: nformat(result.beat) }) : '';
    $('best-entry').disabled = !scan?.results?.length;
    $('closest-beat').disabled = !result || !Number.isFinite(result.gap);
    $('phase-track-status').textContent = view.runner && !scan ? tr('probing') : '';
    $('phase-resolution').textContent = scan ? tr('resolution', { phases: scan.results.length, samples: scan.sampleCount }) : '';
  }

  function syncControls() {
    $('undo').disabled = past.length === 0;
    $('redo').disabled = future.length === 0;
    $('compare').setAttribute('aria-pressed', String(view.compare));
    $('compare-overlay').hidden = !view.compare;
    $('grid').setAttribute('aria-pressed', String(view.grid));
    $('trails').setAttribute('aria-pressed', String(view.trails));
    $('solo').setAttribute('aria-pressed', String(view.solo));
    $('show-runner').checked = view.runner;
    $('play-run').hidden = !view.runner;
    $('phase-track').hidden = !view.runner;
    $('form-description').textContent = tr(`${model.score.form}Desc`);
    for (const button of $$('.preset')) button.setAttribute('aria-pressed', String(button.dataset.form === model.score.form));
    for (const field of [...fields, ...waypointInputs]) field.refresh();
    const [strand, bead] = view.selected || [0, 0];
    $('strand-index').max = model.score.strands - 1;
    $('bead-index').max = model.score.beads - 1;
    $('strand-index').value = strand;
    $('bead-index').value = bead;
    $('probe-section').hidden = !view.selected;
    $('clear-delays').disabled = delayFor('offsets') === 0 && delayFor('pins') === 0;
    const { phase, period } = model.score;
    $('phase-advance-slider').max = period;
    $('phase-advance-slider').value = phase >= 0 && phase <= period ? phase : S.wrap(phase, period);
    $('phase-cursor').max = model.score.period;
    $('phase-cursor').value = model.runner.entry >= 0 && model.runner.entry <= period ? model.runner.entry : S.wrap(model.runner.entry, period);
    $('phase-cursor').setAttribute('aria-valuetext', `${nformat(S.wrap(model.runner.entry, model.score.period))} ${tr('beats')}`);
    $('trail-readout').textContent = `${nformat(model.score.period * view.trailLength)} ${tr('beatShort')}`;
    showPlayState();
    showEntryReading();
    updateTimeMarks();
  }

  function endEdit(event) {
    if (editSource === event.currentTarget) editSource = null;
  }

  function commit(next, source = null, pathChanged = true) {
    if (!source || editSource !== source) {
      past.push(model);
      if (past.length > 64) past.shift();
    }
    editSource = source;
    future.length = 0;
    useModel(next, pathChanged);
  }

  function useModel(next, pathChanged = true) {
    const old = model;
    model = next;
    if (old.score.form !== next.score.form) view.camera = S.homeCamera(next.score.form);
    if (view.selected && (view.selected[0] >= model.score.strands || view.selected[1] >= model.score.beads)) {
      view.selected = null;
      view.solo = false;
    }
    if (old.score !== next.score || old.runner !== next.runner) {
      if (view.mode === 'run') {
        const [start, end] = timelineWindow();
        view.beat = S.clamp(view.beat, start, end);
        if (start === end) view.playing = false;
      } else if (old.score.period !== next.score.period) {
        view.beat = S.wrap(view.beat, next.score.period);
      }
      if (old.runner.points.length !== next.runner.points.length) buildWaypoints();
      if (old.score !== next.score || (pathChanged && old.runner !== next.runner)) queueScan();
      else if (old.runner.entry !== next.runner.entry) queueEntry();
    }
    syncControls();
    mark();
  }

  function undo() {
    if (!past.length) return;
    editSource = null;
    future.push(model);
    useModel(past.pop());
  }

  function redo() {
    if (!future.length) return;
    editSource = null;
    past.push(model);
    useModel(future.pop());
  }

  function addNumber(parent, id, key, read, update, opts = {}) {
    const label = document.createElement('label');
    label.className = 'numeric-field';
    const caption = document.createElement('span');
    if (strings[key]) caption.dataset.text = key;
    caption.textContent = tr(key);
    const cell = document.createElement('span');
    cell.className = 'number-cell';
    const input = document.createElement('input');
    input.type = 'number';
    input.id = id;
    input.step = opts.integer ? '1' : 'any';
    input.inputMode = opts.integer ? 'numeric' : 'decimal';
    if (opts.min !== undefined) input.min = opts.min;
    if (opts.max !== undefined) input.max = opts.max;
    cell.append(input);
    if (opts.unit) {
      const unit = document.createElement('span');
      unit.className = 'unit';
      if (strings[opts.unit]) unit.dataset.text = opts.unit;
      unit.textContent = tr(opts.unit);
      cell.append(unit);
    }
    label.append(caption, cell);
    parent.append(label);

    const refresh = (force = false) => {
      if (force || document.activeElement !== input) {
        input.value = displayNumber(read());
        input.removeAttribute('aria-invalid');
      }
      if (opts.disabled) input.disabled = opts.disabled();
    };
    function apply(event) {
      const value = input.valueAsNumber;
      if (!Number.isFinite(value) || !input.validity.valid || (opts.integer && !Number.isInteger(value))) {
        input.setAttribute('aria-invalid', 'true');
        if (event.type === 'change') setStatus('invalidNumber', { field: tr(key) }, 'error');
        return;
      }
      if (value === read() || input.value === displayNumber(read())) return;
      const before = status;
      const valid = update(value, input);
      if (valid) {
        input.removeAttribute('aria-invalid');
        if (status === before && status.tone) setStatus('ready');
      } else input.setAttribute('aria-invalid', 'true');
    }
    if (!opts.commitOnly) input.addEventListener('input', apply);
    input.addEventListener('change', (event) => { apply(event); endEdit(event); });
    input.addEventListener('blur', (event) => { refresh(true); endEdit(event); });
    refresh(true);
    return { refresh };
  }

  function setScore(field, value, source) {
    if (model.score[field] === value) return true;
    const draft = { ...model.score, [field]: value };
    if (draft.strands * draft.beads > 65536) { setStatus('invalidShape', {}, 'error'); return false; }
    const smaller = draft.strands < model.score.strands || draft.beads < model.score.beads;
    if (smaller) {
      draft.offsets = draft.offsets.filter(([i]) => i < draft.strands);
      draft.pins = draft.pins.filter(([i, j]) => i < draft.strands && j < draft.beads);
    }
    try {
      const score = Engine.validate(draft);
      // The sampler consumes immutable score values. Parameter edits can reuse delay arrays.
      score.offsets = draft.offsets;
      score.pins = draft.pins;
      const runner = model.runnerEdited ? model.runner : S.createRunner(score);
      if (draft.offsets.length < model.score.offsets.length || draft.pins.length < model.score.pins.length) setStatus('droppedDelays');
      commit({ ...model, score, runner }, source);
      return true;
    } catch {
      setStatus('invalidNumber', { field: tr(field) }, 'error');
      return false;
    }
  }

  function loadScore(score, note) {
    const runner = model.runnerEdited ? model.runner : S.createRunner(score);
    view.selected = null;
    view.hover = null;
    view.solo = false;
    commit({ ...model, score, reference: score, runner });
    setStatus(note, { formName: score.form });
  }

  function selectBead(key, reveal = false) {
    view.selected = key;
    view.hover = null;
    if (!key) view.solo = false;
    if (reveal) {
      setPlaying(false);
      openTab('timing');
    }
    if (key) setStatus('selected', { strand: key[0], bead: key[1] });
    else if (status.key === 'selected') setStatus('ready');
    syncControls();
    mark();
  }

  function showPetalStudy() {
    if (view.runner) showRunner(false);
    view.camera = S.homeCamera('bloom');
    seek(0);
    selectBead([4321, 2], true);
    setStatus('petalStudyReady');
  }

  function selectSavedTiming(score) {
    if (score.pins.length === 1 && score.offsets.every(([strand]) => strand === score.pins[0][0])) {
      selectBead(score.pins[0].slice(0, 2), true);
    } else if (score.pins.length === 0 && score.offsets.length === 1) {
      selectBead([score.offsets[0][0], 0], true);
    }
  }

  function delayFor(field) {
    const [strand, bead] = view.selected || [0, 0];
    if (field === 'offsets') return model.score.offsets.find(([i]) => strand === i)?.[1] ?? 0;
    return model.score.pins.find(([i, j]) => strand === i && bead === j)?.[2] ?? 0;
  }

  function withDelay(score, field, key, value) {
    const keep = field === 'offsets' ? ([i]) => i !== key[0] : (row) => !S.sameKey(row, key);
    const delays = score[field].filter(keep);
    if (value !== 0) delays.push(field === 'offsets' ? [key[0], value] : [...key, value]);
    delays.sort(([i, j], [k, l]) => (i - k) || (field === 'pins' ? j - l : 0));
    return { ...score, [field]: delays };
  }

  function setDelay(field, value, source) {
    const key = view.selected || [0, 0];
    view.selected = key;
    commit({ ...model, score: withDelay(model.score, field, key, value) }, source);
    return true;
  }

  function resetDelays() {
    const key = view.selected || [0, 0];
    const score = withDelay(withDelay(model.score, 'offsets', key, 0), 'pins', key, 0);
    commit({ ...model, score });
  }

  function setRunner(runner, source = null, pathChanged = true) {
    try { S.pathFromJson(S.pathToJson(runner)); }
    catch { setStatus('invalidPath', {}, 'error'); return false; }
    commit({ ...model, runner, runnerEdited: true }, source, pathChanged);
    return true;
  }

  function setEntry(entry, source) {
    return entry === model.runner.entry || setRunner(S.shiftPath(model.runner, entry), source, false);
  }

  function setDuration(newDuration, source) {
    const oldDuration = S.duration(model.runner);
    if (oldDuration <= 0 || newDuration <= 0) return false;
    const { entry } = model.runner;
    const points = model.runner.points.map((point) => ({ ...point, beat: entry + (point.beat - entry) * (newDuration / oldDuration) }));
    return setRunner({ ...model.runner, points }, source);
  }

  function setWaypoint(index, field, value, source) {
    const points = model.runner.points.slice();
    const current = points[index];
    if (field === 'beat') points[index] = { ...current, beat: model.runner.entry + value };
    else points[index] = { ...current, position: current.position.map((n, coordinate) => coordinate === field ? value : n) };
    return setRunner({ ...model.runner, points }, source);
  }

  function buildWaypoints() {
    const region = $('waypoints');
    const { points } = model.runner;
    waypointInputs = [];
    region.replaceChildren();
    points.forEach((_, index) => {
      const group = document.createElement('div');
      group.className = 'waypoint';
      const heading = document.createElement('header');
      const name = document.createElement('span');
      name.dataset.waypointName = index;
      name.textContent = tr('waypoint', { index });
      heading.append(name);
      if (points.length > 1 && index !== 0) {
        const remove = document.createElement('button');
        remove.type = 'button';
        remove.className = 'icon';
        remove.textContent = '×';
        remove.dataset.waypointRemove = index;
        remove.setAttribute('aria-label', tr('removeWaypoint', { index }));
        remove.addEventListener('click', () => {
          const enabled = model.runner.points.filter((_, i) => i !== index);
          setRunner({ ...model.runner, points: enabled });
          $('add-waypoint').focus();
        });
        heading.append(remove);
      }
      const grid = document.createElement('div');
      grid.className = 'waypoint-grid';
      waypointInputs.push(addNumber(grid, `point-${index}-beat`, 'waypointBeat', () => model.runner.points[index].beat - model.runner.entry,
        (value, input) => setWaypoint(index, 'beat', value, input), { min: 0, unit: 'beatShort', disabled: () => index === 0 }));
      ['X', 'Y', 'Z'].forEach((ax, component) => {
        waypointInputs.push(addNumber(grid, `point-${index}-${ax}`, ax, () => model.runner.points[index].position[component],
          (value, input) => setWaypoint(index, component, value, input), { unit: 'm' }));
      });
      group.append(heading, grid);
      region.append(group);
    });
    $('add-waypoint').disabled = points.length >= 1024;
  }

  function addWaypoint() {
    const points = model.runner.points.slice();
    if (points.length === 1) {
      const size = model.score.period / 4;
      const beat = model.runner.entry + size;
      if (beat <= 1000000) points.push({ beat, position: [...points[0].position] });
      else {
        const entry = model.runner.entry - size;
        points.unshift({ beat: entry, position: [...points[0].position] });
      }
    } else {
      let longest = 1;
      for (let index = 2; index < points.length; index += 1) {
        if (points[index].beat - points[index - 1].beat > points[longest].beat - points[longest - 1].beat) longest = index;
      }
      const midpoint = (points[longest - 1].beat + points[longest].beat) / 2;
      points.splice(longest, 0, { beat: midpoint, position: S.pointAt(model.runner, midpoint) });
    }
    setRunner({ ...model.runner, entry: points[0].beat, points });
  }

  function createFields() {
    const structure = [
      ['strands', 1, 65536, '', true], ['beads', 1, 2048, '', true],
      ['spanRadius', 0.001, 10000, 'm'], ['height', 0, 10000, 'm'], ['turns', -64, 64, ''], ['core', 0.0001, 1000, 'm'],
    ];
    const motion = [['period', 0.01, 100000, 'beatShort'], ['phase', -1000000, 1000000, 'beatShort']];
    for (const [parent, params] of [[$('shape-fields'), structure], [$('motion-fields'), motion]]) {
      for (const [key, min, max, unit, integer] of params) {
        fields.push(addNumber(parent, `score-${key}`, key, () => model.score[key],
          (value, input) => setScore(key, value, input), { min, max, unit, integer, commitOnly: integer }));
      }
    }
    for (const [field, key] of [['offsets', 'strandDelay'], ['pins', 'beadDelay']]) {
      fields.push(addNumber($('delay-fields'), key, key, () => delayFor(field),
        (value, input) => setDelay(field, value, input), { min: -1000000, max: 1000000, unit: 'beatShort' }));
    }
    fields.push(addNumber($('runner-fields'), 'runner-radius', 'runnerRadius', () => model.runner.radius,
      (value, input) => setRunner({ ...model.runner, radius: value }, input), { min: 0, unit: 'm' }));
    fields.push(addNumber($('runner-fields'), 'runner-entry', 'entryBeat', () => model.runner.entry,
      setEntry, { min: -1000000, max: 1000000, unit: 'beatShort' }));
    fields.push(addNumber($('runner-fields'), 'runner-duration', 'duration', () => S.duration(model.runner),
      setDuration, { min: Number.MIN_VALUE, unit: 'beatShort', disabled: () => model.runner.points.length === 1 }));
    buildWaypoints();
  }

  function openTab(name) {
    view.tab = name;
    for (const tab of $$('[role="tab"]')) {
      const active = tab.dataset.tab === name;
      tab.setAttribute('aria-selected', String(active));
      tab.tabIndex = active ? 0 : -1;
      $(`panel-${tab.dataset.tab}`).hidden = !active;
    }
    if (name === 'runner' && !view.runnerVisited) {
      view.runnerVisited = true;
      showRunner(true);
    }
  }

  function showRunner(enabled) {
    view.runner = enabled;
    if (!enabled && view.mode === 'run') leaveRun();
    queueScan();
    syncControls();
    mark();
  }

  function drive(generator, valid, finish) {
    function slice() {
      if (!valid()) return;
      const deadline = performance.now() + 6;
      do {
        const next = generator.next();
        if (next.done) { finish(next.value); return; }
      } while (performance.now() < deadline);
      setTimeout(slice, 0);
    }
    setTimeout(slice, 0);
  }

  function* scanPhases(score, runner, times, phases) {
    const results = [];
    for (let slot = 0; slot < phases; slot += 1) {
      const entry = score.period * slot / phases;
      const result = yield* S.phaseProbe(score, runner, entry, times, Render.periodicSample);
      results.push({ ...result, entry });
    }
    return results;
  }

  function queueScan() {
    const token = ++scanToken;
    clearTimeout(scanTimer);
    scan = null;
    phaseDirty = true;
    queueEntry();
    if (!view.runner) return;
    scanTimer = setTimeout(() => {
      const { score, runner } = model;
      const plan = S.samplingPlan(score, runner.points.length);
      const times = S.pathSampleTimes(runner, plan.intervals, plan.knots);
      drive(scanPhases(score, runner, times, plan.phases), () => token === scanToken, (results) => {
        scan = { results, sampleCount: times.length };
        phaseDirty = true;
        showEntryReading();
      });
    }, 100);
  }

  function queueEntry() {
    const token = ++entryToken;
    clearTimeout(entryTimer);
    entryResult = null;
    if (!view.runner) return;
    entryTimer = setTimeout(() => {
      const { score, runner } = model;
      const plan = S.samplingPlan(score, runner.points.length);
      const times = S.pathSampleTimes(runner, plan.intervals, plan.knots);
      drive(S.phaseProbe(score, runner, runner.entry, times, Render.periodicSample), () => token === entryToken, (result) => {
        entryResult = result;
        showEntryReading();
      });
    }, 55);
  }

  function toggleCompare() {
    view.compare = !view.compare;
    syncControls();
    mark();
  }

  function leaveRun() {
    view.mode = 'loop';
    view.beat = S.wrap(view.beat, model.score.period);
    updateTimeMarks();
    showPlayState();
    mark();
  }

  function switchRun() {
    if (view.mode === 'run') { leaveRun(); return; }
    view.mode = 'run';
    view.beat = model.runner.entry;
    updateTimeMarks();
    setPlaying(true);
  }

  function seek(time) {
    const [start, end] = timelineWindow();
    view.beat = S.clamp(time, start, end);
    setPlaying(false);
  }

  function renderState() {
    const { score, reference, runner } = model;
    let runnerPosition = null;
    if (view.runner) {
      const beat = view.mode === 'run' ? view.beat : runner.entry + S.wrap(view.beat - runner.entry, score.period);
      if (beat >= runner.entry && beat <= S.endBeat(runner)) runnerPosition = S.pointAt(runner, beat);
    }
    return {
      ...view, score, reference: view.compare ? reference : null,
      scale: view.compare ? Math.max(S.extent(score), S.extent(reference)) : S.extent(score),
      path: view.runner ? runner : null, runnerPosition,
    };
  }

  function updateFrameReadouts() {
    const [start, end] = timelineWindow();
    $('time').textContent = nformat(view.beat);
    $('scrub').value = view.beat;
    $('scrub').style.setProperty('--progress', `${end > start ? 100 * (view.beat - start) / (end - start) : 0}%`);
    $('scrub').setAttribute('aria-valuetext', `${nformat(view.beat)} ${tr('beats')}`);
    const selected = lastDraw.selected;
    if (view.tab === 'timing' && selected && S.sameKey(selected.key, view.selected)) {
      $('probe-position').textContent = `${selected.center.map((n) => nformat(n, 3)).join(', ')} m`;
      $('probe-velocity').textContent = `${selected.velocity.map((n) => nformat(n, 3)).join(', ')} m/${tr('beatShort')}`;
      $('probe-radius').textContent = `${displayNumber(selected.radius)} m`;
    }
    if (view.runner && scan) {
      const read = lastDraw.runnerReading;
      $('phase-track-status').textContent = read ? tr('frameGap', { gap: nformat(read.gap, 3) }) : '';
    }
    const { strands, beads } = model.score;
    const total = strands * beads;
    const shown = lastDraw.visibleCount;
    const stats = tr(view.solo ? 'soloStats' : shown < total ? 'subset' : 'stats', { strands, total, shown });
    if (stats !== lastStats) {
      $('score-stats').textContent = stats;
      lastStats = stats;
    }
  }

  function frame(now) {
    const delta = Math.min(0.08, (now - frameTime) / 1000);
    if (view.playing && frameTime) {
      view.beat += delta * view.speed;
      const [start, end] = timelineWindow();
      if (view.beat >= end && view.mode === 'run') { view.beat = end; setPlaying(false); }
      else if (view.beat >= end) view.beat = start + S.wrap(view.beat - start, end - start);
      dirty = true;
    }
    frameTime = now;
    if (dirty) {
      const state = renderState();
      if (visibleSurfaces.scene) {
        mainDraw = Render.scene($('scene'), Render.fitSurface($('scene')), state);
        lastDraw = mainDraw;
      }
      if (visibleSurfaces.mobile) {
        const preview = $('mobile-preview');
        const mobileDraw = Render.scene(preview, Render.fitSurface(preview), {
          ...state, reference: null, grid: false, hover: null,
        });
        if (!visibleSurfaces.scene) lastDraw = mobileDraw;
      }
      if (lastDraw) updateFrameReadouts();
      dirty = false;
    }
    if (phaseDirty && view.runner) {
      Render.phasePlot($('phase-plot'), scan?.results);
      phaseDirty = false;
    }
    requestAnimationFrame(frame);
  }

  function download(blob, name) {
    const url = URL.createObjectURL(blob);
    const link = document.createElement('a');
    link.href = url;
    link.download = name;
    document.body.append(link);
    link.click();
    link.remove();
    setTimeout(() => URL.revokeObjectURL(url), 1000);
  }

  function saveJson(value, name, note) {
    download(new Blob([`${JSON.stringify(value, null, 2)}\n`], { type: 'application/json' }), name);
    setStatus(note);
  }

  async function openJson(event, kind) {
    const input = event.currentTarget;
    const file = input.files[0];
    input.value = '';
    if (!file) return;
    try {
      const text = (await file.text()).replace(/^\uFEFF/, '');
      const data = JSON.parse(text);
      if (kind === 'score') {
        const score = Engine.validate(data);
        loadScore(score, 'openedScore');
        selectSavedTiming(score);
        setStatus('openedScore');
      } else {
        const runner = S.pathFromJson(data);
        commit({ ...model, runner, runnerEdited: true });
        openTab('runner');
        if (!view.runner) showRunner(true);
        setStatus('openedRunner');
      }
    } catch (error) {
      const detail = lang === 'ja' ? '' : error.message;
      setStatus(kind === 'score' ? 'invalidScore' : 'invalidPath', { detail }, 'error');
    }
  }

  function savePng() {
    setStatus('savingPng');
    const state = renderState();
    const name = `utsuroi-${state.score.form}-${nformat(state.beat)}.png`;
    const canvas = document.createElement('canvas');
    const viewport = $('scene');
    const ratio = Math.min(3, 1920 / Math.max(viewport.clientWidth, viewport.clientHeight));
    const width = viewport.clientWidth;
    const height = viewport.clientHeight;
    canvas.width = Math.round(width * ratio);
    canvas.height = Math.round(height * ratio);
    Render.scene(canvas, { width, height, ratio }, {
      ...state, grid: false, reference: null, guides: false, hover: null, path: null, backdrop: false,
    });
    canvas.toBlob((png) => {
      if (!png) { setStatus('pngError', {}, 'error'); return; }
      download(png, name);
      setStatus('savedPng');
    }, 'image/png');
  }

  function newCamera() {
    view.camera = S.homeCamera(model.score.form);
    mark();
  }

  function toggleView(key) {
    view[key] = !view[key];
    $(key).setAttribute('aria-pressed', String(view[key]));
    mark();
  }

  function zoom(factor) {
    view.camera.zoom = S.clamp(view.camera.zoom * factor, 0.24, 3.3);
    mark();
  }

  function orbit(dx, dy) {
    view.camera.yaw += dx;
    view.camera.pitch = S.clamp(view.camera.pitch + dy, -1.52, 1.52);
    mark();
  }

  function beadAt(event) {
    const rect = $('scene').getBoundingClientRect();
    const x = event.clientX - rect.left;
    if (view.compare && x < rect.width * view.split) return null;
    return S.pick(mainDraw?.points || [], x, event.clientY - rect.top);
  }

  function bindCamera() {
    const pointers = new Map();
    let drag = false;
    let pinchGap = 0;
    const spread = () => {
      const [first, second] = pointers.values();
      return Math.hypot(first.x - second.x, first.y - second.y);
    };
    on('scene', 'pointerdown', (event) => {
      if (event.button !== 0) return;
      if (pointers.size === 0) drag = false;
      $('scene').setPointerCapture(event.pointerId);
      const { clientX: x, clientY: y } = event;
      pointers.set(event.pointerId, { x, y, startX: x, startY: y });
      if (pointers.size >= 2) { drag = true; pinchGap = spread(); }
    });
    on('scene', 'pointermove', (event) => {
      const pointer = pointers.get(event.pointerId);
      const { clientX: x, clientY: y } = event;
      if (!pointer) {
        const next = beadAt(event);
        if (!S.sameKey(view.hover, next) && (view.hover || next)) { view.hover = next; mark(); }
        return;
      }
      const dx = x - pointer.x;
      const dy = y - pointer.y;
      pointer.x = x;
      pointer.y = y;
      if (pointers.size >= 2) {
        const next = spread();
        if (pinchGap > 2) zoom(next / pinchGap);
        pinchGap = next;
      } else if (drag || Math.hypot(x - pointer.startX, y - pointer.startY) > 4) {
        drag = true;
        view.hover = null;
        orbit(dx * 0.008, dy * 0.008);
      }
    });
    on('scene', 'pointerup', (event) => {
      if (!pointers.has(event.pointerId)) return;
      if (pointers.size === 1 && !drag) {
        const key = beadAt(event);
        if (key) {
          selectBead(key, true);
          if (event.pointerType === 'touch' && visibleSurfaces.scene && matchMedia('(max-width: 760px)').matches) {
            $('inspector-title').scrollIntoView({ block: 'start' });
          }
        }
      }
      pointers.delete(event.pointerId);
    });
    for (const event of ['pointercancel', 'lostpointercapture']) {
      on('scene', event, (pointer) => pointers.delete(pointer.pointerId));
    }
    on('scene', 'pointerleave', () => { view.hover = null; mark(); });
    on('scene', 'wheel', (event) => {
      if (event.ctrlKey || event.metaKey) return;
      event.preventDefault();
      const units = event.deltaMode === 1 ? 16 : event.deltaMode === 2 ? 140 : 1;
      zoom(Math.exp(-event.deltaY * units * 0.0016));
    }, { passive: false });
    on('scene', 'keydown', (event) => {
      const motions = { ArrowLeft: [-.09, 0], ArrowRight: [.09, 0], ArrowUp: [0, -.09], ArrowDown: [0, .09] };
      if (motions[event.key]) { event.preventDefault(); orbit(...motions[event.key]); }
      if (event.key === '+' || event.key === '=') { event.preventDefault(); zoom(1.12); }
      if (event.key === '-') { event.preventDefault(); zoom(1 / 1.12); }
    });
  }

  function bindKeys() {
    document.addEventListener('keydown', (event) => {
      if (event.defaultPrevented || $('shortcuts').open || $('film').open || event.altKey) return;
      const tag = event.target.tagName;
      if (tag === 'INPUT' || tag === 'SELECT') return;
      const key = event.key.toLowerCase();
      if (event.ctrlKey || event.metaKey) {
        if (key === 'z' || key === 'y') {
          event.preventDefault();
          if (key === 'y' || event.shiftKey) redo(); else undo();
        }
        return;
      }
      if (key === 'arrowleft' || key === 'arrowright') {
        if (tag === 'BUTTON' || tag === 'SUMMARY') return;
        event.preventDefault();
        seek(view.beat + (key === 'arrowleft' ? -0.125 : 0.125));
      }
      if (event.repeat) return;
      if (key === ' ' && tag !== 'BUTTON' && tag !== 'SUMMARY') { event.preventDefault(); setPlaying(!view.playing); }
      if (key === 'r') newCamera();
      if (key === 't') toggleView('trails');
      if (key === 'g') toggleView('grid');
      if (key === 'c') toggleCompare();
      if (key === 'escape') selectBead(null);
      if (key === '?') $('shortcuts').showModal();
    });
  }

  function bindControls() {
    on('language', 'click', () => {
      lang = lang === 'ja' ? 'en' : 'ja';
      try { localStorage.setItem('utsuroi-language', lang); } catch { /* Available only in some file URL contexts. */ }
      for (const node of $$('[data-waypoint-name]')) node.textContent = tr('waypoint', { index: node.dataset.waypointName });
      for (const button of $$('[data-waypoint-remove]')) button.setAttribute('aria-label', tr('removeWaypoint', { index: button.dataset.waypointRemove }));
      applyTranslations();
    });
    on('help', 'click', () => $('shortcuts').showModal());
    on('close-help', 'click', () => $('shortcuts').close());
    on('undo', 'click', undo);
    on('redo', 'click', redo);
    on('compare', 'click', toggleCompare);
    on('set-reference', 'click', () => {
      if (model.reference !== model.score) commit({ ...model, reference: model.score });
      setStatus('referenceSet');
    });
    on('split', 'input', () => {
      view.split = $('split').valueAsNumber / 100;
      $('compare-overlay').style.setProperty('--split', `${view.split * 100}%`);
      mark();
    });
    on('grid', 'click', () => toggleView('grid'));
    on('trails', 'click', () => toggleView('trails'));
    on('frame', 'click', newCamera);
    on('png', 'click', savePng);
    const film = Film.bind({
      translate: tr,
      snapshot: () => ({ ...renderState(), camera: { ...view.camera }, filmRange: timelineWindow() }),
      freeze: () => { const playing = view.playing; setPlaying(false); return playing; },
      restore: (playing) => setPlaying(playing),
      download,
      saved: (frames) => setStatus('filmSaved', { frames }),
    });
    on('sequence', 'click', film.open);
    on('petal-study', 'click', () => { loadScore(petalScore(), 'loaded'); showPetalStudy(); });
    on('solo', 'click', () => {
      if (!view.selected) selectBead([0, 0]);
      view.solo = !view.solo;
      syncControls();
      mark();
    });
    on('open-score', 'click', () => $('score-file').click());
    on('score-file', 'change', (event) => openJson(event, 'score'));
    on('save-score', 'click', () => saveJson(model.score, `utsuroi-${model.score.form}.json`, 'savedScore'));
    on('open-runner', 'click', () => $('runner-file').click());
    on('runner-file', 'change', (event) => openJson(event, 'runner'));
    on('save-runner', 'click', () => saveJson(S.pathToJson(model.runner), 'utsuroi-runner.json', 'savedRunner'));
    for (const preset of $$('.preset')) preset.addEventListener('click', () => loadScore(Engine.preset(preset.dataset.form), 'loaded'));
    on('play', 'click', () => setPlaying(!view.playing));
    on('rewind', 'click', () => seek(timelineWindow()[0]));
    on('play-run', 'click', switchRun);
    on('speed', 'change', () => { view.speed = Number($('speed').value); });
    on('scrub', 'input', () => seek($('scrub').valueAsNumber));
    on('trail-length', 'input', () => {
      view.trailLength = $('trail-length').valueAsNumber / 100;
      $('trail-readout').textContent = `${nformat(model.score.period * view.trailLength)} ${tr('beatShort')}`;
      mark();
    });
    on('phase-advance-slider', 'input', (event) => setScore('phase', event.target.valueAsNumber, event.target));
    on('phase-cursor', 'input', (event) => {
      const phase = event.target.valueAsNumber;
      if (setEntry(phase, event.target)) {
        if (view.mode === 'run') leaveRun();
        seek(phase);
      }
    });
    for (const id of ['phase-advance-slider', 'phase-cursor']) {
      on(id, 'change', endEdit);
      on(id, 'blur', endEdit);
    }
    on('show-runner', 'change', () => showRunner($('show-runner').checked));
    on('best-entry', 'click', () => {
      const best = scan?.results.reduce((a, b) => a.gap >= b.gap ? a : b);
      if (!best || !setEntry(best.entry)) return;
      if (view.mode === 'run') leaveRun();
      seek(best.entry);
    });
    on('closest-beat', 'click', () => {
      if (!entryResult) return;
      view.mode = 'run';
      updateTimeMarks();
      seek(entryResult.beat);
    });
    on('add-waypoint', 'click', addWaypoint);
    on('clear-delays', 'click', resetDelays);
    for (const id of ['strand-index', 'bead-index']) {
      on(id, 'change', () => {
        const [strand, bead] = [$('strand-index').valueAsNumber, $('bead-index').valueAsNumber];
        if ([strand, bead].every(Number.isInteger) && strand >= 0 && strand < model.score.strands && bead >= 0 && bead < model.score.beads) selectBead([strand, bead]);
        else syncControls();
      });
    }
    const tabs = $$('[role="tab"]');
    tabs.forEach((button, index) => {
      button.addEventListener('click', () => openTab(button.dataset.tab));
      button.addEventListener('keydown', (event) => {
        const target = { ArrowLeft: index - 1, ArrowRight: index + 1, Home: 0, End: tabs.length - 1 }[event.key];
        if (target === undefined) return;
        event.preventDefault();
        const next = tabs[S.wrap(target, tabs.length)];
        next.focus();
        openTab(next.dataset.tab);
      });
    });
  }

  createFields();
  bindControls();
  bindCamera();
  bindKeys();
  applyTranslations();
  if (dive) {
    openTab('runner');
    view.camera = {yaw:.56,pitch:.27,zoom:1.23};
    seek(model.runner.entry+.75);
  }
  if (petals) showPetalStudy();

  const resize = new ResizeObserver(() => {
    for (const button of $$('.preset')) Render.thumbnail(button.querySelector('canvas'), presets.get(button.dataset.form));
    phaseDirty = true;
    mark();
  });
  resize.observe($('viewport'));
  resize.observe($('preset-list'));
  resize.observe($('phase-plot'));
  resize.observe($('mobile-preview-wrap'));
  const surfaces = new IntersectionObserver((entries) => {
    for (const entry of entries) visibleSurfaces[entry.target.id === 'viewport' ? 'scene' : 'mobile'] = entry.isIntersecting;
    mark();
  });
  surfaces.observe($('viewport'));
  surfaces.observe($('mobile-preview-wrap'));
  requestAnimationFrame(frame);
})();
