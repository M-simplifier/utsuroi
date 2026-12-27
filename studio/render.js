/* A Canvas 2D renderer with perspective projection and deterministic beat trails. */
(function (root) {
  'use strict';

  const { clamp, wrap, mix, extent, projector, homeCamera, sameKey, closestGap, previewIndices, selectionIndices } = root.UtsuroiSpatial;
  const palette = [
    ['#a3f9ce', '#5cf3c2', '#effff2'],
    ['#edce92', '#e7aa62', '#fff1c5'],
    ['#83dbdd', '#49abc1', '#e5ffff'],
    ['#e6a394', '#ec8d79', '#ffebd8'],
    ['#b5ecd5', '#54c9a8', '#f0fff7'],
    ['#d0df9d', '#a7c770', '#f7ffd8'],
    ['#c2dced', '#84bed8', '#f1f8ff'],
    ['#dbb4c5', '#ba789e', '#f9e5f2'],
  ];
  const warm = ['#ffd2a0', '#eb977a', '#fff1ce'];
  const sprites = new Map();
  const layouts = new WeakMap();
  const tau = Math.PI * 2;

  function fitSurface(canvas, ratio = Math.min(root.devicePixelRatio || 1, 2)) {
    const width = Math.max(1, canvas.clientWidth);
    const height = Math.max(1, canvas.clientHeight);
    if (canvas.width !== Math.round(width * ratio) || canvas.height !== Math.round(height * ratio)) {
      canvas.width = Math.round(width * ratio);
      canvas.height = Math.round(height * ratio);
    }
    return { width, height, ratio };
  }

  function plan(indices) {
    const count = indices.length;
    return { indices, cache: new Map(), steps: count <= 500 ? 10 : count <= 2000 ? 7 : count <= 6000 ? 5 : 4 };
  }

  function layout(score) {
    if (layouts.has(score)) return layouts.get(score);
    const count = score.strands * score.beads;
    const prepared = { count, sampler: root.Utsuroi.prepare(score), preview: plan(previewIndices(score)) };
    layouts.set(score, prepared);
    return prepared;
  }

  function drawPlan(score, prepared, selected, solo, full) {
    if (!solo && full && prepared.preview.indices.length === prepared.count) return prepared.preview;
    if (!solo && full) {
      prepared.full ??= plan(Array.from({ length: prepared.count }, (_, index) => index));
      return prepared.full;
    }
    if (!selected || (!solo && prepared.preview.indices.length === prepared.count)) return prepared.preview;
    if (prepared.focus?.strand === selected[0] && prepared.focus.solo === solo) return prepared.focus.plan;
    const included = selectionIndices(score, selected);
    if (!included.length) return prepared.preview;
    const indices = solo ? included : [...new Set([...prepared.preview.indices, ...included])].sort((a, b) => a - b);
    prepared.focus = { strand: selected[0], solo, plan: plan(indices) };
    return prepared.focus.plan;
  }

  function periodicSample(score, time, indices) {
    return layout(score).sampler.sample(Math.abs(time) <= 1000000 ? time : wrap(time, score.period), indices);
  }

  function trackFrames(score, beat, trailLength, prepared) {
    const step = score.period * trailLength / prepared.steps;
    const stamp = Math.floor(beat / step);
    if (step !== prepared.cacheStep) {
      prepared.cache.clear();
      prepared.cacheStep = step;
    }
    const history = [];
    for (let index = 0; index < prepared.steps; index += 1) {
      const time = stamp - index;
      if (!prepared.cache.has(time)) {
        const sampled = periodicSample(score, time * step, prepared.indices);
        prepared.cache.set(time, sampled.map(({ center }) => center));
      }
      history.push(prepared.cache.get(time));
    }
    for (const time of prepared.cache.keys()) {
      if (time > stamp + 1 || time < stamp - prepared.steps - 1) prepared.cache.delete(time);
    }
    return history;
  }

  function glowSprite(color) {
    if (sprites.has(color)) return sprites.get(color);
    const image = document.createElement('canvas');
    image.width = image.height = 72;
    const context = image.getContext('2d');
    const light = context.createRadialGradient(36, 36, 0, 36, 36, 36);
    light.addColorStop(0, `${color}c0`);
    light.addColorStop(0.14, `${color}86`);
    light.addColorStop(0.38, `${color}25`);
    light.addColorStop(0.75, `${color}08`);
    light.addColorStop(1, `${color}00`);
    context.fillStyle = light;
    context.fillRect(0, 0, 72, 72);
    sprites.set(color, image);
    return image;
  }

  function circle(context, point, radius) {
    context.beginPath();
    context.arc(point.x, point.y, radius, 0, tau);
  }

  function line(context, a, b) {
    if (!a || !b) return;
    context.moveTo(a.x, a.y);
    context.lineTo(b.x, b.y);
  }

  function inView(point, width, height, padding) {
    return point && point.x >= -padding && point.x <= width + padding && point.y >= -padding && point.y <= height + padding;
  }

  function grid(context, project, score, scale, camera, width, height) {
    const ground = -score.height * 0.5 - scale * 0.07;
    context.save();
    context.lineWidth = 0.7;
    for (let index = 1; index <= 4; index += 1) {
      const radius = scale * (0.27 + index * 0.235);
      context.strokeStyle = index === 3 ? '#80b6a74a' : '#719f9528';
      context.beginPath();
      let prior = null;
      for (let tick = 0; tick <= 120; tick += 1) {
        const angle = tick * tau / 120;
        const point = project([radius * Math.cos(angle), ground, radius * Math.sin(angle)]);
        line(context, prior, point);
        prior = point;
      }
      context.stroke();
    }
    const inner = scale * 1.165;
    context.strokeStyle = '#91b1a439';
    context.beginPath();
    for (let index = 0; index < 60; index += 1) {
      const angle = index * tau / 60;
      const cos = Math.cos(angle);
      const sin = Math.sin(angle);
      const outer = inner + scale * (index % 5 === 0 ? .066 : .027);
      line(context, project([cos * inner, ground, sin * inner]), project([cos * outer, ground, sin * outer]));
    }
    context.stroke();
    context.strokeStyle = '#a9bb9b2e';
    context.beginPath();
    line(context, project([-inner, ground, 0]), project([inner, ground, 0]));
    line(context, project([0, ground, -inner]), project([0, ground, inner]));
    context.stroke();
    context.strokeStyle = '#b9e0bc39';
    context.setLineDash([2, 5]);
    context.beginPath();
    line(context, project([0, ground, 0]), project([0, score.height * 0.5 + scale * 0.13, 0]));
    context.stroke();
    context.setLineDash([]);
    const mini = projector(60, 56, 1, { ...camera, zoom: 1 });
    const axes = [[1, 0, 0], [0, 1, 0], [0, 0, 1]];
    const colors = ['#e99d8e', '#88dcb4', '#e5c587'];
    context.translate(width - 60, height - 75);
    axes.forEach((axis, i) => {
      const end = mini(axis);
      context.strokeStyle = context.fillStyle = colors[i];
      context.beginPath();
      line(context, mini([0, 0, 0]), end);
      context.stroke();
      circle(context, end, 1.4);
      context.fill();
    });
    context.restore();
  }

  function rails(context, current, selected) {
    const paths = palette.map(() => new Path2D());
    const focusPath = new Path2D();
    let prior = null;
    for (const point of current) {
      const focused = selected && point && point.key[0] === selected[0];
      if (point && prior && point.key[0] === prior.key[0] && point.key[1] > prior.key[1] &&
          (focused ? point.key[1] === prior.key[1]+1 : Math.hypot(point.x - prior.x, point.y - prior.y) < 43)) {
        const path = focused ? focusPath : paths[point.color];
        line(path, prior, point);
      }
      prior = point;
    }
    context.lineWidth = 0.65;
    paths.forEach((path, i) => {
      context.strokeStyle = `${palette[i][0]}3a`;
      context.stroke(path);
    });
    if (selected) {
      context.lineWidth = 3.5;
      context.strokeStyle = '#09191299';
      context.stroke(focusPath);
      context.lineWidth = 1.35;
      context.strokeStyle = '#ffbc70ed';
      context.stroke(focusPath);
    }
  }

  function trails(context, frames, current, project, width, height) {
    let previous = current;
    frames.forEach((frame, age) => {
      const colorPaths = palette.map(() => new Path2D());
      const next = frame.map(project);
      next.forEach((point, i) => {
        const before = previous[i];
        if (!before || !point || !inView(point, width, height, 40) ||
            Math.hypot(point.x - before.x, point.y - before.y) > Math.min(width, height) * 0.39) return;
        if (!current[i]) return;
        line(colorPaths[current[i].color], before, point);
      });
      const decay = (1 - age / frames.length) ** 1.9;
      context.lineWidth = 0.5 + decay * 0.62;
      context.globalAlpha = 0.43 * decay;
      colorPaths.forEach((path, i) => {
        context.strokeStyle = palette[i][1];
        context.stroke(path);
      });
      previous = next;
    });
    context.globalAlpha = 1;
  }

  function points(context, ordered, scale, selected, thumbnails = false) {
    context.globalCompositeOperation = 'screen';
    for (const point of ordered) {
      const color = selected && selected[0] === point.key[0] ? warm : palette[point.color];
      const radius = point.radius;
      const light = clamp(0.78 + point.depth / scale * 0.19, 0.42, 1);
      const halo = thumbnails ? Math.max(3.2, radius * 2.7) : Math.max(6.5, radius * 3.15);
      context.globalAlpha = (thumbnails ? 0.59 : 0.66) * light;
      context.drawImage(glowSprite(color[1]), point.x - halo, point.y - halo, halo * 2, halo * 2);
      circle(context, point, radius);
      context.globalAlpha = thumbnails ? light * 0.90 : light;
      context.fillStyle = color[0];
      context.fill();
      if (!thumbnails && radius > 1.55) {
        context.globalAlpha = 0.66 * light;
        circle(context, { x: point.x - radius * .23, y: point.y - radius * .26 }, radius * .53);
        context.fillStyle = color[2];
        context.fill();
      }
    }
    context.globalCompositeOperation = 'source-over';
    context.globalAlpha = 1;
  }

  function selection(context, point, hover) {
    if (!point) return;
    const outline = Math.max(7, point.radius + 4);
    const color = hover ? '#d4ece0' : '#f5c18f';
    circle(context, point, outline);
    context.lineWidth = hover ? 0.75 : 1.1;
    context.strokeStyle = color;
    context.stroke();
    if (!hover) {
      context.beginPath();
      context.moveTo(point.x - outline - 4, point.y);
      context.lineTo(point.x - outline, point.y);
      context.moveTo(point.x + outline, point.y);
      context.lineTo(point.x + outline + 4, point.y);
      context.stroke();
    }
  }

  function runnerTrack(context, runner, project, position, samples) {
    const points = runner.points.map(({ position: location }) => project(location));
    context.strokeStyle = '#dec18caa';
    context.lineWidth = 1.25;
    context.setLineDash([4, 4]);
    context.beginPath();
    for (let i = 1; i < points.length; i += 1) line(context, points[i - 1], points[i]);
    context.stroke();
    context.setLineDash([]);
    for (const point of points) {
      if (!point) continue;
      context.fillStyle = '#e8ce97';
      context.fillRect(point.x - 2, point.y - 2, 4, 4);
    }
    if (!position) return null;
    const projected = project(position);
    const reading = closestGap(samples, position, runner.radius);
    if (!projected) return reading;
    const touching = reading.gap <= 0;
    const color = touching ? '#ffac9a' : '#ffdc9f';
    if (touching && reading.bead) {
      const other = project(reading.bead.center);
      selection(context, other && { ...other, radius: other.pixels * reading.bead.radius }, false);
      context.strokeStyle = color;
      context.beginPath();
      line(context, projected, other);
      context.stroke();
    }
    const radius = clamp(projected.pixels * runner.radius, 3, 38);
    const halo = radius * 3.2;
    context.drawImage(glowSprite(color), projected.x - halo, projected.y - halo, halo * 2, halo * 2);
    circle(context, projected, radius);
    context.strokeStyle = color;
    context.lineWidth = 1.35;
    context.fillStyle = touching ? '#e9977ebf' : '#ffe4b2a6';
    context.fill();
    context.stroke();
    return reading;
  }

  function renderFormation(context, width, height, score, beat, settings) {
    const { camera, scale, selected, hover, backdrop = true, thumbnail = false, path, runnerPosition, solo = false, full = false, guides = true } = settings;
    const project = projector(width, height, scale, camera, thumbnail ? 1.05 : 1);
    const prepared = drawPlan(score, layout(score), selected, solo, full);
    const sampled = periodicSample(score, beat, prepared.indices);
    const all = sampled.map((bead) => {
      const point = project(bead.center);
      if (!point) return null;
      return { ...point, key: bead.key, radius: clamp(bead.radius * point.pixels, thumbnail ? 0.55 : 0.87, 22), color: bead.key[0] % palette.length };
    });
    const visible = all.filter((point) => inView(point, width, height, 26));
    const focus = guides ? selected : null;
    const selectedModel = focus ? sampled.find((bead) => sameKey(bead.key, focus)) : null;
    const selectedPoint = focus ? visible.find((point) => sameKey(point.key, focus)) : null;
    const focusPoints = focus ? visible.filter((point) => point.key[0] === focus[0]) : [];
    const bodyPoints = focus ? visible.filter((point) => point.key[0] !== focus[0]) : visible;
    if (backdrop && settings.grid) grid(context, project, score, scale, camera, width, height);
    if (settings.trails && !thumbnail) trails(context, trackFrames(score, beat, settings.trailLength, prepared), all, project, width, height);
    rails(context, all, focus);
    bodyPoints.sort((a, b) => a.depth - b.depth);
    points(context, bodyPoints, scale, null, thumbnail);
    if (focusPoints.length) {
      // Dim the field slightly under the chosen strand so that it reads even
      // in a dense bloom. The transparent export omits this editing layer.
      if (!solo) {
        context.fillStyle = '#07110f25';
        context.fillRect(0, 0, width, height);
      }
      focusPoints.sort((a, b) => a.depth - b.depth);
      points(context, focusPoints, scale, focus, thumbnail);
      rails(context, focusPoints.slice().sort((a, b) => a.key[1] - b.key[1]), focus);
    }
    let runnerReading = null;
    if (path) {
      const beads = runnerPosition && prepared.indices.length < score.strands * score.beads ? periodicSample(score, beat) : sampled;
      runnerReading = runnerTrack(context, path, project, runnerPosition, beads);
    }
    if (guides && hover && !sameKey(selected, hover)) selection(context, visible.find((point) => sameKey(point.key, hover)), true);
    selection(context, selectedPoint, false);
    return { points: visible, selected: selectedModel, visibleCount: prepared.indices.length, runnerReading };
  }

  function scene(canvas, size, state) {
    const { width, height, ratio } = size;
    const context = canvas.getContext('2d');
    context.setTransform(ratio, 0, 0, ratio, 0, 0);
    context.clearRect(0, 0, width, height);
    if (state.reference) {
      const split = width * state.split;
      context.save();
      context.beginPath();
      context.rect(0, 0, split, height);
      context.clip();
      renderFormation(context, width, height, state.reference, state.beat, { ...state, path: null, guides: false, hover: null });
      context.restore();
      context.save();
      context.beginPath();
      context.rect(split, 0, width - split, height);
      context.clip();
      const live = renderFormation(context, width, height, state.score, state.beat, state);
      context.restore();
      return live;
    }
    return renderFormation(context, width, height, state.score, state.beat, state);
  }

  function thumbnail(canvas, score) {
    const { width, height, ratio } = fitSurface(canvas, Math.min(root.devicePixelRatio || 1, 1.5));
    if (width <= 1 || height <= 1) return;
    const context = canvas.getContext('2d');
    context.setTransform(ratio, 0, 0, ratio, 0, 0);
    context.clearRect(0, 0, width, height);
    const camera = homeCamera(score.form);
    // These views fit the distinct height and width of each formation card.
    camera.zoom = score.form === 'helix' ? 1.04 : 1.13;
    if (score.form === 'bloom') camera.pitch = 0.83;
    renderFormation(context, width, height, score, score.period * 0.07, { scale: extent(score), camera, thumbnail: true });
  }

  function phasePlot(canvas, results) {
    const { width, height, ratio } = fitSurface(canvas);
    const context = canvas.getContext('2d');
    context.setTransform(ratio, 0, 0, ratio, 0, 0);
    context.clearRect(0, 0, width, height);
    if (!results?.length) return;
    const high = Math.max(0.02, ...results.map(({ gap }) => gap));
    const low = Math.min(-0.02, ...results.map(({ gap }) => gap));
    const yAt = (gap) => mix(height - 9, 3, (gap - low) / (high - low));
    context.strokeStyle = '#adc4b367';
    context.lineWidth = 0.8;
    context.beginPath();
    line(context, { x: 0, y: yAt(0) }, { x: width, y: yAt(0) });
    context.stroke();
    const bar = width / results.length;
    results.forEach(({ gap }, index) => {
      context.fillStyle = gap > 0 ? '#80d1a4' : '#e6927f';
      context.fillRect(Math.max(0, (index - .5) * bar), height - 5, bar + (index === 0 ? 0 : .7), 5);
      if (index === 0) context.fillRect(width - bar / 2, height - 5, bar / 2, 5);
    });
    context.strokeStyle = '#d6e7d7';
    context.lineWidth = 0.95;
    context.beginPath();
    results.forEach(({ gap }, index) => context[index === 0 ? 'moveTo' : 'lineTo'](bar * index, yAt(gap)));
    context.lineTo(width, yAt(results[0].gap));
    context.stroke();
  }

  function releaseFullPlan(score) {
    const prepared = layouts.get(score);
    if (prepared) delete prepared.full;
  }

  root.UtsuroiRender = Object.freeze({ fitSurface, periodicSample, scene, thumbnail, phasePlot, releaseFullPlan });
})(globalThis);
