const assert = require('node:assert/strict');
const test = require('node:test');
const spatial = require('../studio/spatial.js');
const sequence = require('../studio/sequence.js');
require('../studio/score.js');
const engine = globalThis.Utsuroi;

test('dense bloom sampling keeps full petals in the preview and retains any selected petal', () => {
  const score = { ...engine.preset('bloom'), strands: 10000, beads: 6, offsets: [[4321, 0.5]], pins: [[9999, 5, -0.25]] };
  const restored = engine.validate(JSON.parse(JSON.stringify(score)));
  const sampler = engine.prepare(restored);
  const focus = spatial.selectionIndices(restored, [4321, 2]);
  const preview = spatial.previewIndices(restored);
  assert.deepEqual(focus, [25926, 25927, 25928, 25929, 25930, 25931]);
  assert.ok(preview.length <= 1400);
  assert.ok(!preview.includes(focus[2]));
  for (let index = 0; index < preview.length; index += 6) {
    assert.deepEqual(preview.slice(index, index + 6), Array.from({ length: 6 }, (_, i) => preview[index] + i));
  }
  const sampled = sampler.sample(0.5, [...focus, 4319 * 6 + 3, 59999]);
  const baseline = engine.prepare({ ...restored, offsets: [], pins: [] });
  assert.deepEqual(sampled.slice(0, 6), baseline.sample(0, focus));
  assert.deepEqual(sampled[6], baseline.sample(0.5, [4319 * 6 + 3])[0]);
  assert.deepEqual(sampled[7], baseline.sample(0.75, [59999])[0]);
  assert.equal(engine.validate({ ...score, strands: 65536, beads: 1, pins: [] }).strands, 65536);
  assert.throws(() => engine.validate({ ...score, strands: 65537, beads: 1, pins: [] }), /strands/);
  assert.throws(() => engine.validate({ ...score, strands: 10000, beads: 7 }), /total beads/);
});

test('sequence beat sampling covers a loop without duplicating its first frame', () => {
  const options = sequence.settings({ start: -1, end: 7, width: 1920, height: 1080, frames: 4 });
  assert.deepEqual(Array.from({ length: 4 }, (_, index) => sequence.beatAt(options, index)), [-1, 1, 3, 5]);
  assert.equal(sequence.beatAt({ ...options, frames: 1 }, 0), -1);
  assert.throws(() => sequence.settings({ ...options, frames: 241 }), /filmFrameLimit/);
  assert.throws(() => sequence.settings({ ...options, width: 3840, height: 3840 }), /filmResolutionLimit/);
  assert.throws(() => sequence.settings({ ...options, width: 3840, height: 2160, frames: 100 }), /filmWorkLimit/);
});

test('ZIP writes a stored frame and matching central directory and rejects oversized output', async () => {
  const archive = new sequence.Archive(256);
  const bytes = new TextEncoder().encode('123456789');
  assert.equal(sequence.crc32(bytes), 0xcbf43926);
  await archive.add('test.png', new Blob([bytes]));
  await assert.rejects(archive.add('overflow.png', new Blob([new Uint8Array(200)])), /filmArchiveLimit/);
  const content = await archive.finish().arrayBuffer();
  const record = new DataView(content);
  assert.equal(record.getUint32(0, true), 0x04034b50);
  assert.equal(record.getUint32(14, true), 0xcbf43926);
  const central = 30 + 'test.png'.length + bytes.length;
  assert.equal(record.getUint32(central, true), 0x02014b50);
  assert.equal(record.getUint32(content.byteLength - 22, true), 0x06054b50);
  assert.equal(record.getUint32(content.byteLength - 6, true), central);
});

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
