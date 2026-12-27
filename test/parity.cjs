/* node test/parity.cjs path/to/utsuroi */
'use strict';
const {execFileSync} = require('node:child_process');
const {resolve} = require('node:path');
const assert = require('node:assert/strict');
require('../studio/score.js');
const U=globalThis.Utsuroi, cli=resolve(process.argv[2]);
function run(args, doc) {
  return JSON.parse(execFileSync(cli,args,{input: doc && JSON.stringify(doc),maxBuffer:1<<24}));
}
let n=0,maxError=0;
function near(x,y) {
  const d=Math.abs(x-y);
  assert.ok(Number.isFinite(d) && d<=2e-10*(1+Math.abs(x)),x+' vs '+y);
  maxError=Math.max(maxError,d);
}
for(const form of ['bloom','helix','torus','orbit']){
  const preset=U.preset(form);
  assert.deepEqual(preset,run(['preset',form]));
  const edited={...preset, phase:.639, offsets:[[1,.8125]], pins:[[0,0,-1.2],[1,0,.5]], turns:-.125};
  for (const score of [preset,edited,{...edited,beads:1,height:0}]){
    for(const t of [-1.375,0,3.125]){
      const fromCli=run(['sample','-',String(t)],score).beads;
      const fromBrowser=U.sample(score,t);
      assert.equal(fromBrowser.length,fromCli.length);
      fromCli.forEach((b,i)=>{
        assert.deepEqual(b.key,fromBrowser[i].key);
        near(b.radius,fromBrowser[i].radius);
        for(const field of ['center','velocity'])
          b[field].forEach((v,j)=>near(v,fromBrowser[i][field][j]));
        n++;
      });
    }
  }
}
for(const invalid of [{form:'oops'},{form:'orbit',beads:0},{form:'helix',extra:true},
  {form:'bloom',pins:[[1,0,1],[1,0,2]]},{form:'torus',offsets:[[-1,0]]}]){
  assert.throws(()=>U.validate(invalid));
  assert.throws(()=>execFileSync(cli,['validate','-'],{input:JSON.stringify(invalid),stdio:'pipe'}));
}
console.log(n+' beads agree between the browser and CLI, largest absolute delta '+maxError);
