/* Shared geometry for the viewport, runner preview and standalone tests. */
(function (root) {
  'use strict';

  const clamp = (n, low, high) => Math.max(low, Math.min(high, n));
  const wrap = (n, period) => ((n % period) + period) % period;
  const mix = (a, b, alpha) => a + (b - a) * alpha;

  function extent(score) {
    return Math.hypot(score.spanRadius * 1.12, score.height * 0.5, score.core);
  }

  function homeCamera(form) {
    return {
      yaw: form === 'orbit' ? 0.58 : 0.40,
      pitch: form === 'helix' ? 0.15 : form === 'bloom' ? 0.54 : 0.32,
      zoom: 1,
    };
  }

  function projector(width, height, scale, camera, magnification = 1) {
    const cy = Math.cos(camera.yaw);
    const sy = Math.sin(camera.yaw);
    const cp = Math.cos(camera.pitch);
    const sp = Math.sin(camera.pitch);
    const distance = (scale * 4) / camera.zoom;
    const focal = Math.min(width, height) * 1.64 * magnification;
    const centerX = width * 0.5;
    const centerY = height * 0.50;
    return ([x, y, z]) => {
      const horizontal = x * cy - z * sy;
      const forward = x * sy + z * cy;
      const vertical = y * cp - forward * sp;
      const depth = forward * cp + y * sp;
      const eye = distance - depth;
      if (eye <= scale * 0.045) return null;
      const pixels = focal / eye;
      return { x: centerX + horizontal * pixels, y: centerY - vertical * pixels, depth, pixels };
    };
  }

  function sameKey(a, b) {
    return Boolean(a && b && a[0] === b[0] && a[1] === b[1]);
  }

  // Keep whole strands when they fit. Sampling the flat bead list at a fixed
  // stride can repeatedly pick the same bead in every strand.
  function previewIndices(score, budget = 1400) {
    const perStrand = Math.min(score.beads, budget);
    const strandStep = Math.max(1, Math.ceil(score.strands / Math.floor(budget / perStrand)));
    const drawnStrands = Math.ceil(score.strands / strandStep);
    const beadStep = Math.max(1, Math.ceil(score.beads / Math.floor(budget / drawnStrands)));
    const indices = [];
    for (let strand = 0; strand < score.strands; strand += strandStep) {
      for (let bead = 0; bead < score.beads; bead += beadStep) indices.push(strand * score.beads + bead);
    }
    return indices;
  }

  function selectionIndices(score, key) {
    if (!key || key[0] < 0 || key[0] >= score.strands || key[1] < 0 || key[1] >= score.beads) return [];
    const start = key[0] * score.beads;
    return Array.from({ length: score.beads }, (_, bead) => start + bead);
  }

  function pick(points, x, y) {
    let best = null;
    let bestDistance = Infinity;
    for (const point of points) {
      const distance = Math.hypot(point.x - x, point.y - y);
      if (distance > Math.max(point.radius + 4, 8)) continue;
      if (distance < bestDistance || (distance === bestDistance && point.depth > best.depth)) {
        best = point;
        bestDistance = distance;
      }
    }
    return best ? best.key : null;
  }

  function createRunner(score) {
    const x = Number((Math.max(score.spanRadius + score.core * 2, extent(score) * 0.78) * 1.16).toPrecision(7));
    const y = Number((score.height * 0.035).toPrecision(7));
    return {
      entry: 0,
      radius: Number(Math.max(0.001, Math.min(score.spanRadius * 0.04, 0.27)).toPrecision(7)),
      points: [
        { beat: 0, position: [-x, y, 0] },
        { beat: Number((score.period * 0.48).toPrecision(8)), position: [x, y, 0] },
      ],
    };
  }

  function pathFromJson(data) {
    if (!data || typeof data !== 'object' || !Number.isFinite(data.radius) || data.radius < 0) {
      throw new Error('radius');
    }
    if (!Array.isArray(data.waypoints) || data.waypoints.length < 1 || data.waypoints.length > 1024) throw new Error('waypoints');
    let previous = -Infinity;
    const entry = data.waypoints[0]?.beat;
    const points = data.waypoints.map((waypoint) => {
      if (!waypoint || !Number.isFinite(waypoint.beat) || Math.abs(waypoint.beat) > 1000000 || waypoint.beat <= previous) {
        throw new Error('beat');
      }
      if (!Array.isArray(waypoint.position) || waypoint.position.length !== 3 ||
          !waypoint.position.every(Number.isFinite)) throw new Error('position');
      previous = waypoint.beat;
      return { beat: waypoint.beat, position: [...waypoint.position] };
    });
    return { radius: data.radius, entry, points };
  }

  function pathToJson(runner) {
    return { radius: runner.radius, waypoints: runner.points };
  }

  function shiftPath(runner, entry) {
    if (entry === runner.entry) return runner;
    const points = runner.points.map((point) => ({ ...point, beat: entry + (point.beat - runner.entry) }));
    return { ...runner, entry, points };
  }

  function endBeat(runner) {
    return runner.points[runner.points.length - 1].beat;
  }

  function duration(runner) {
    return endBeat(runner) - runner.entry;
  }

  function pointAt(runner, beat) {
    const points = runner.points;
    if (beat <= runner.entry) return points[0].position;
    if (beat >= endBeat(runner)) return points[points.length - 1].position;
    let left = 0;
    let right = points.length - 1;
    while (right - left > 1) {
      const middle = Math.floor((left + right) / 2);
      if (points[middle].beat <= beat) left = middle;
      else right = middle;
    }
    const a = points[left];
    const b = points[right];
    const fraction = (beat - a.beat) / (b.beat - a.beat);
    return a.position.map((coordinate, index) =>
      coordinate * (1 - fraction) + b.position[index] * fraction);
  }

  function closestGap(beads, [x, y, z], radius) {
    let gap = Infinity;
    let bead = null;
    for (const candidate of beads) {
      const dx = candidate.center[0] - x;
      const dy = candidate.center[1] - y;
      const dz = candidate.center[2] - z;
      const squared = dx * dx + dy * dy + dz * dz;
      const distance = (Number.isFinite(squared) ? Math.sqrt(squared) : Math.hypot(dx, dy, dz)) - radius - candidate.radius;
      if (distance < gap) {
        gap = distance;
        bead = candidate;
      }
    }
    return { gap, bead };
  }

  function samplingPlan(score, waypointCount = 2) {
    const budget = 2200000 / (score.strands * score.beads);
    const intervals = clamp(Math.floor(Math.sqrt(budget)), 4, 52);
    const knots = Math.min(waypointCount, Math.max(2, Math.floor(budget / 12)));
    const phases = clamp(Math.floor(budget / (intervals + knots)), 6, 72);
    return { intervals, phases, knots };
  }

  function pathSampleTimes(runner, intervals, knots = runner.points.length) {
    const start = runner.entry;
    const end = endBeat(runner);
    const times = new Set([start, end]);
    for (let i = 1; i < knots - 1; i += 1) {
      const index = Math.round(i * (runner.points.length - 1) / (knots - 1));
      times.add(runner.points[index].beat);
    }
    for (let i = 1; i < intervals; i += 1) times.add(mix(start, end, i / intervals));
    return Array.from(times).sort((a, b) => a - b);
  }

  // A generator lets each frame evaluate a bounded amount of the preview.
  function* phaseProbe(score, runner, entry, times, sample) {
    let result = { gap: Infinity, beat: entry, key: null };
    for (const time of times) {
      const beat = entry === runner.entry ? time : entry + (time - runner.entry);
      const beads = sample(score, beat);
      const { gap, bead } = closestGap(beads, pointAt(runner, time), runner.radius);
      if (gap < result.gap) result = { gap, beat, key: bead.key };
      yield;
    }
    return result;
  }

  root.UtsuroiSpatial = Object.freeze({
    clamp, wrap, mix, extent, homeCamera, projector, sameKey, previewIndices, selectionIndices, pick,
    createRunner, pathFromJson, pathToJson, shiftPath, endBeat, duration, pointAt, closestGap,
    samplingPlan, pathSampleTimes, phaseProbe,
  });
  if (typeof module !== 'undefined') module.exports = root.UtsuroiSpatial;
})(globalThis);
