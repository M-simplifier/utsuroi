/* The sequence dialog owns a frozen score and camera during a render. */
(function (root) {
  'use strict';

  const { settings, beatAt, Archive } = root.UtsuroiSequence;
  const render = root.UtsuroiRender;
  const $ = (id) => document.getElementById(`film${id ? '-' + id : ''}`);
  const fieldIds = ['start', 'end', 'width', 'height', 'frames', 'density', 'trails'];
  const yieldFrame = () => new Promise((resolve) => setTimeout(resolve, 0));

  function paint(canvas, state, options, index, ratio = 1) {
    const { width, height } = options;
    const pixelsWide = Math.max(1, Math.round(width * ratio));
    const pixelsHigh = Math.max(1, Math.round(height * ratio));
    if (canvas.width !== pixelsWide) canvas.width = pixelsWide;
    if (canvas.height !== pixelsHigh) canvas.height = pixelsHigh;
    render.scene(canvas, { width, height, ratio }, {
      ...state, beat: beatAt(options, index), grid: false, guides: false, backdrop: false,
      hover: null, reference: null, path: null, trails: options.trails,
      full: options.density === 'full',
    });
  }

  function encode(canvas) {
    return new Promise((resolve, reject) => {
      canvas.toBlob((blob) => {
        if (blob) resolve(blob);
        else reject(new Error('pngError'));
      }, 'image/png');
    });
  }

  function bind({ translate, snapshot, freeze, restore, download, saved }) {
    let take = null;
    let wasPlaying = false;
    let job = null;
    let previewFrame = null;

    function note(key, args, error = false) {
      $('status').textContent = key ? translate(key, args) : '';
      $('status').dataset.error = String(error);
    }

    function read() {
      return settings({
        ...Object.fromEntries(fieldIds.slice(0, 5).map((id) => [id, $(id).valueAsNumber])),
        density: $('density').value, trails: $('trails').checked,
      });
    }

    function drawPreview() {
      if (!take || !$('').open || job) return;
      try {
        const options = read();
        const size = Math.min(390 / options.width, 250 / options.height, 1);
        const index = Math.min(options.frames, $('index').valueAsNumber) - 1;
        $('index').max = options.frames;
        $('index').value = index + 1;
        const beat = beatAt(options, index);
        $('caption').textContent = translate('filmAt', { index: index + 1, frames: options.frames, beat: Number(beat.toPrecision(7)) });
        paint($('canvas'), take, options, index, size);
      } catch (error) {
        note(error.message.startsWith('film') ? error.message : 'pngError', {}, true);
      }
    }

    function queuePreview() {
      note('');
      cancelAnimationFrame(previewFrame);
      previewFrame = requestAnimationFrame(drawPreview);
    }

    function open() {
      if (job) return;
      take = snapshot();
      wasPlaying = freeze();
      const [start, end] = take.filmRange;
      $('start').value = start;
      $('end').value = end > start ? end : start + take.score.period;
      $('trails').checked = take.trails;
      $('index').value = 1;
      $('solo-note').hidden = !take.solo;
      $('progress').hidden = true;
      $('').showModal();
      queuePreview();
    }

    function changeJobUI(running) {
      for (const id of [...fieldIds, 'index', 'save']) $(id).disabled = running;
      for (const id of ['pause', 'cancel', 'progress']) $(id).hidden = !running;
      $('pause').textContent = translate('filmPause');
    }

    async function checkpoint(active) {
      await yieldFrame();
      while (active.paused && !active.canceled) await new Promise((resume) => { active.resume = resume; });
      active.resume = null;
      return !active.canceled;
    }

    function cancel() {
      if (job) {
        job.canceled = true;
        job.resume?.();
      }
    }

    function pause() {
      if (!job || job.canceled) return;
      job.paused = !job.paused;
      $('pause').textContent = translate(job.paused ? 'filmResume' : 'filmPause');
      if (job.paused) note('filmPaused');
      else {
        note('filmRendering', { current: $('progress').value, total: $('progress').max });
        job.resume?.();
      }
    }

    async function save(event) {
      event.preventDefault();
      if (job) return;
      let options;
      try { options = read(); }
      catch (error) { note(error.message, {}, true); return; }
      const state = take;
      const canvas = document.createElement('canvas');
      const zip = new Archive();
      const active = { paused: false, canceled: false, resume: null };
      job = active;
      $('progress').max = options.frames;
      $('progress').value = 0;
      changeJobUI(true);
      $('pause').focus();
      note('filmRendering', { current: 0, total: options.frames });
      try {
        const files = [];
        for (let index = 0; index < options.frames; index += 1) {
          if (!(await checkpoint(active))) break;
          paint(canvas, state, options, index);
          const png = await encode(canvas);
          if (active.canceled) break;
          const file = `frame-${String(index + 1).padStart(4, '0')}.png`;
          await zip.add(file, png);
          files.push({ file, beat: beatAt(options, index) });
          $('progress').value = index + 1;
          if (!active.paused && (index % 8 === 7 || index + 1 === options.frames)) {
            note('filmRendering', { current: index + 1, total: options.frames });
          }
        }
        if (await checkpoint(active)) {
          const manifest = { ...options, camera: state.camera, form: state.score.form, files };
          if (state.solo && state.selected) manifest.soloStrand = state.selected[0];
          await zip.add('sequence.json', new Blob([`${JSON.stringify(manifest, null, 2)}\n`], { type: 'application/json' }));
          if (await checkpoint(active)) {
            download(zip.finish(), `utsuroi-${state.score.form}-frames.zip`);
            note('filmSaved', { frames: options.frames });
            saved(options.frames);
          }
        }
        if (active.canceled) note('filmCanceled');
      } catch (error) {
        if (active.canceled) note('filmCanceled');
        else note(error.message.startsWith('film') ? error.message : 'pngError', {}, true);
      } finally {
        canvas.width = canvas.height = 1;
        render.releaseFullPlan(state.score);
        job = null;
        changeJobUI(false);
        if ($('').open) $('save').focus();
      }
    }

    for (const id of [...fieldIds, 'index']) $(id).addEventListener('input', queuePreview);
    $('form').addEventListener('submit', save);
    $('close').addEventListener('click', () => $('').close());
    $('pause').addEventListener('click', pause);
    $('cancel').addEventListener('click', cancel);
    $('').addEventListener('cancel', (event) => {
      if (job) { event.preventDefault(); cancel(); }
    });
    $('').addEventListener('close', () => {
      cancel();
      cancelAnimationFrame(previewFrame);
      if (take) render.releaseFullPlan(take.score);
      take = null;
      restore(wasPlaying);
    });
    return Object.freeze({ open });
  }

  root.UtsuroiFilm = Object.freeze({ bind });
})(globalThis);
