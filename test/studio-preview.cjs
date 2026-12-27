const assert = require('node:assert/strict');
const test = require('node:test');
const spatial = require('../studio/spatial.js');

test('runner path edits use relative beats and export absolute CLI beats', () => {
  const json = {
    radius: 0.2,
    waypoints: [
      { beat: -3, position: [-4, 0, 2] },
      { beat: -1, position: [0, 4, 4] },
      { beat: 5, position: [4, 4, 4] },
    ],
  };
  const runner = spatial.pathFromJson(json);
  assert.deepEqual(spatial.pathToJson(runner), json);
  assert.equal(spatial.duration(runner), 8);
  assert.deepEqual(spatial.pointAt(runner, -2), [-2, 2, 3]);
  assert.deepEqual(spatial.pointAt(runner, 2), [2, 4, 4]);
  assert.deepEqual(spatial.pathSampleTimes(runner, 3), [-3, -1, -3 + 8 * (1 / 3), -3 + 8 * (2 / 3), 5]);
  assert.deepEqual(spatial.pathToJson(spatial.shiftPath(runner, 2)).waypoints.map(({ beat }) => beat), [2, 4, 10]);
});

test('stationary paths and times at the CLI limit validate', () => {
  const json = { radius: 0, waypoints: [{ beat: 1000000, position: [1, 2, 3] }] };
  const runner = spatial.pathFromJson(json);
  assert.deepEqual(spatial.pathToJson(runner), json);
  assert.deepEqual(spatial.pathSampleTimes(runner, 24), [1000000]);
  assert.throws(() => spatial.pathFromJson({ ...json, radius: -1 }), /radius/);
  assert.throws(() => spatial.pathFromJson({ ...json, waypoints: [...json.waypoints, ...json.waypoints] }), /beat/);
  assert.throws(() => spatial.pathFromJson({ ...json, waypoints: [{ ...json.waypoints[0], beat: 1000001 }] }), /beat/);
});

test('absolute path times retain close waypoint pairs far from entry', () => {
  const json = {
    radius: 0,
    waypoints: [-1000000, 0, 1e-12, 1].map((beat, index) => ({ beat, position: [index, 0, 0] })),
  };
  const runner = spatial.pathFromJson(json);
  assert.deepEqual(spatial.pathToJson(runner), json);
  assert.deepEqual(spatial.pointAt(runner, 0.5e-12), [1.5, 0, 0]);
});

test('phase preview applies the entry beat and both physical radii', () => {
  const runner = spatial.pathFromJson({
    radius: .2,
    waypoints: [{ beat: 0, position: [-1, 0, 0] }, { beat: 2, position: [1, 0, 0] }],
  });
  const sample = (_score, time) => [{ key: [1, 4], center: [0, time - 3, 0], radius: .3 }];
  const generator = spatial.phaseProbe({}, runner, 2, [0, 1, 2], sample);
  let current = generator.next();
  while (!current.done) current = generator.next();
  assert.deepEqual(current.value, { gap: -.5, beat: 3, key: [1, 4] });
});

test('camera preserves Y up and picks the foreground key when beads overlap', () => {
  const project = spatial.projector(800, 500, 5, { yaw: 0, pitch: 0, zoom: 1 });
  const near = project([0, 0, 2]);
  const far = project([0, 0, -2]);
  const up = project([0, 2, 0]);
  assert.equal(near.x, 400);
  assert.equal(near.y, 250);
  assert.ok(up.y < near.y);
  assert.ok(near.pixels > far.pixels);
  assert.deepEqual(spatial.pick([
    { ...far, key: [3, 1], radius: 3 },
    { ...near, key: [2, 9], radius: 3 },
  ], 400, 250), [2, 9]);
  assert.equal(spatial.pick([{ ...near, key: [2, 9], radius: 3 }], 420, 250), null);
});
