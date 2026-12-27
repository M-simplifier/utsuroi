/* From a clean checkout: node tools/site.mjs. Uses only Node core and GHC. */
import {join, resolve} from 'node:path';
import {readFileSync, writeFileSync, readdirSync, mkdirSync, mkdtempSync} from 'node:fs';
import {execFileSync} from 'node:child_process';
const scratch = resolve('.work/site');
mkdirSync(scratch, {recursive:true});
const out = mkdtempSync(join(scratch, 'public-'));
function scene(name) {
  const dir = join('.work', 'site', name);
  mkdirSync(dir, {recursive:true});
  const exe = join(dir, process.platform==='win32' ? name+'.exe' : name);
  execFileSync('ghc',['-O1','-XGHC2021','-isrc','-outputdir',dir,'examples/'+name+'.hs','-o',exe],{stdio:'inherit'});
  return JSON.parse(execFileSync(exe,[],{maxBuffer:8<<20}));
}
const scenes = {...scene('Wake'), ...scene('Flow')}, windows = scene('Passage');
for (const scene of Object.values(scenes)) {
  const keys = new Map();
  scene.frames = scene.frames.map(f => f.marks.map(m => {
    const k = JSON.stringify(m.id);
    if (!keys.has(k)) keys.set(k,keys.size);
    return [keys.get(k),...m.xyz, ...m.rgb.map(c=>Math.round(255*c)),m.radius,m.opacity,m.glow];
  }));
}
function copyWeb(src, dest) {
  mkdirSync(dest,{recursive:true});
  for (const item of readdirSync(src,{withFileTypes:true})) {
    if (item.isFile() && /\.(html|js|css|svg)$/.test(item.name))
      writeFileSync(join(dest,item.name), readFileSync(join(src,item.name)));
  }
}
copyWeb('site',out);
copyWeb('studio',join(out,'studio'));
writeFileSync(join(out,'plates.js'),'globalThis.plates='+JSON.stringify({scenes,windows})+';\n');
writeFileSync(join(out,'.nojekyll'),'');
if(!readFileSync(join(out,'index.html'),'utf8').includes('studio/score.js')) throw Error('score.js missing');
console.log(out);
