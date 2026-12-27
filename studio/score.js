/* Utsuroi. The browser interpretation of src/Utsuroi.hs. No network, no eval. */
(() => {
  'use strict';
  const tau = 2 * Math.PI;
  const { sin, cos, SQRT2 } = Math;
  const forms = new Map([
    ['helix', [2, 72, 4, 14, 1.75, 8, .18]],
    ['bloom', [8, 48, 6, 5, 1, 8, .115]],
    ['torus', [3, 120, 5, 4, 3, 12, .105]],
    ['orbit', [12, 40, 5, 6, 2, 16, .09]]
  ]);
  function preset(form) {
    if (!forms.has(form)) throw Error('Expected helix, bloom, torus or orbit');
    const [strands, beads, spanRadius, height, turns, period, core] = forms.get(form);
    return { form, strands, beads, spanRadius, height, turns, period, core,
             phase: 0, offsets: [], pins: [] };
  }
  function range(x, a, b, label, integer = false) {
    if (!Number.isFinite(x) || x < a || x > b || (integer && !Number.isInteger(x)))
      throw Error(label + ' outside ' + a + ' … ' + b);
  }
  function validate(doc) {
    if (!doc || typeof doc !== 'object' || Array.isArray(doc)) throw Error('Expected score object');
    const s = preset(doc.form);
    for (const k of Object.keys(doc)) {
      if (!Object.hasOwn(s, k)) throw Error('Unknown score field: ' + k);
      s[k] = doc[k];
    }
    const n = s.strands, m = s.beads;
    range(n,1,65536,'strands',true);
    range(m,1,2048,'beads',true);
    range(n*m,1,65536,'total beads');
    range(s.spanRadius,.001,10000,'spanRadius');
    range(s.height,0,10000,'height');
    range(s.turns,-64,64,'turns');
    range(s.period,.01,100000,'period');
    range(s.core,.0001,1000,'core');
    range(s.phase,-1e6,1e6,'phase');
    for (const name of ['offsets','pins']) {
      const pin = name === 'pins';
      const rows = s[name], ids = new Set();
      if (!Array.isArray(rows) || rows.length > (pin ? n*m : n)) throw Error('Invalid ' + name);
      s[name] = rows.map(row => {
        if (!Array.isArray(row) || row.length !== (pin ? 3 : 2)) throw Error('Invalid ' + name);
        range(row[0],0,n-1,'strand',true);
        if (pin) range(row[1],0,m-1,'bead',true);
        const id = row[0]*2048 + (pin ? row[1] : 0);
        if (ids.has(id)) throw Error('Duplicate ' + name);
        ids.add(id);
        range(row[pin?2:1],-1e6,1e6,'delay');
        return row.slice();
      });
    }
    return s;
  }
  function prepare(score) {
    const s = validate(score);
    const {form,strands:n,beads:m,spanRadius:r,height:h,turns,period,core,phase} = s;
    const ds = new Map(s.offsets), ps = new Map(s.pins.map(([i,j,d]) => [i*2048+j,d]));
    const omega = tau / period;
    function bead(t, i, j) {
        const a = tau*i/n, start = t+phase-(ds.get(i) || 0);
        const u = tau*j/m, w = omega*(start-(ps.get(i*2048+j) || 0));
        let angle, x, y, z, dx, dy, dz;
        if (form === 'helix') {
          const f = j/Math.max(1,m-1);
          angle = a + tau*turns*f + w;
          x = r; y = h*(f-.5); z = dx = dy = dz = 0;
        } else if (form === 'bloom') {
          const q = (1-cos(u))*.5, b = w+turns*a+.45*sin(u);
          const c = cos(b), l = sin(b), tip = r*.79*q, side = r*.295*sin(u);
          angle = a+w; x = .21*r+tip*(.77+.23*c);
          y = h*((q-.42)*l-.08*sin(2*u)); z = side*(.75+.25*c);
          dx = -.23*tip*l; dy = h*(q-.42)*c; dz = -.25*side*l;
        } else if (form === 'torus') {
          const b = turns*u+a-w;
          angle = u+w; x = r*(.72+.28*cos(b)); y = .5*h*sin(b); z = dz = 0;
          dx = .28*r*sin(b); dy = -.5*h*cos(b);
        } else {
          const b = turns*u+a, d = r/SQRT2, e = h/(2*SQRT2);
          const xx = cos(u)*cos(w)-sin(b)*sin(w), dd = -cos(u)*sin(w)-sin(b)*cos(w);
          const yy = sin(u)*cos(2*w)-cos(b)*sin(2*w), zz = sin(u)*sin(2*w)+cos(b)*cos(2*w);
          x = d*xx; y = e*yy; z = d*zz;
          dx = d*dd; dy = -2*e*zz; dz = 2*d*yy;
        }
        if (angle !== undefined) {
          const c = cos(angle), l = sin(angle);
          const px = x, vx = dx-z, vz = dz+x;
          x = c*px-l*z; z = l*px+c*z;
          dx = c*vx-l*vz; dz = l*vx+c*vz;
        }
        return {key:[i,j], center:[x,y,z], radius:core, velocity:[omega*dx,omega*dy,omega*dz]};
    }
    function sampleAt(t, indices) {
      range(t,-1e6,1e6,'beat');
      if (indices !== undefined) {
        return indices.map((index) => {
          range(index, 0, n*m-1, 'bead index', true);
          const i = Math.floor(index/m);
          return bead(t, i, index-i*m);
        });
      }
      const result = new Array(n*m);
      for (let i=0; i<n; ++i) {
        for (let j=0; j<m; ++j) result[i*m+j] = bead(t, i, j);
      }
      return result;
    }
    return Object.freeze({sample: sampleAt});
  }
  function sample(score, t) { return prepare(score).sample(t); }
  globalThis.Utsuroi = Object.freeze({preset, validate, prepare, sample});
})();
