# Utsuroi Studio

Open [`studio/index.html`](../studio/index.html) in a modern browser. The editor runs directly from disk with JavaScript enabled and the accompanying `studio` files in the same directory. Use the language button to switch between English and Japanese. `?lang=ja&form=bloom` opens the Japanese interface on Bloom.

## Shape and timing

Choose a formation, then change its geometry, period, or phase in the Shape panel. The timeline uses beats. Scrubbing pauses playback. Drag the 3D view to orbit and use the wheel or a pinch to zoom. Frame restores the starting camera. Trails show where each bead was earlier in time.

Click a bead to pause and open Timing on its strand and bead indices. You can also enter those indices directly. A positive strand delay shifts every bead in that strand later. A positive bead delay adds to the strand delay for that bead. Phase advances the entire formation. Selection and delays stay associated with their indices as the playhead moves.

On a phone, a live preview at the top of the inspector lets you see the effect while editing below the main viewport.

Open a score or choose a preset to start with that score as reference A. Compare shows A and the active score B at the same beat with the same camera. Drag the comparison slider to change where the two meet. To start comparing from a later edit, set the current score as reference A in the Shape panel. Undo and redo cover edits to the score, reference and runner path.

The help dialog lists keyboard controls. The focused viewport uses arrow keys to orbit and `+` or `−` to zoom. Outside fields and viewport controls, Space plays or pauses and the horizontal arrow keys step through time by an eighth of a beat. A reduced-motion preference starts the preview paused.

## Delay one petal out of 10,000

Choose **10,000-petal study** below the formations, or open `studio/index.html?study=petals&lang=en`. Bloom opens with 10,000 strands of six beads each and strand 4321 selected. Set **Strand delay** to `0.5` in Timing. Use **Solo strand** to see its motion by itself, or compare the unedited and edited timings with A/B. The selected strand is drawn even when the viewport thins the formation. Enter any strand and bead index to select a different petal.

Save the score as JSON and open it again to continue editing. With a single delayed strand, Timing opens on that strand. Scores can have up to 65,536 strands, 2,048 beads per strand and 65,536 beads in total.

## Export frames for compositing

Set the camera in the viewport, then choose **Sequence** next to **PNG**. Set the beat range, frame count and dimensions. Drag the preview slider to inspect any frame at the output aspect ratio. Enable trails when you want motion traces in the images. Dense formations can export at preview density or with every bead. When **Solo strand** is on, both PNG export controls render that strand by itself.

**Save PNG sequence (.zip)** writes numbered, transparent PNGs and `sequence.json` with the beat of each frame and the camera. The end beat is excluded. For example, four frames from beat 0 to beat 8 sample beats 0, 2, 4 and 6, so a one-period sequence does not repeat its first frame. Studio pauses the playhead while the dialog is open. Pause export and Resume export work between frames. Cancel export stops the job and discards the unfinished ZIP.

Exports support up to 240 frames, up to 3,840 pixels on either side and up to 8,294,400 pixels per frame. The total limit is 600 million frame pixels and 80 MiB for the ZIP. A large full-density export can take several seconds per frame on slower devices.

## Runner path

The Runner panel shows a path and a graph of minimum sampled clearance by entry phase. Clearance is the distance from the runner center to the nearest bead center, minus both sphere radii, minimized over the sampled times. Zero or a negative gap means contact at a sampled time. The estimated minimum for the exact entry beat appears in the inspector.

Edit the runner's radius and entry beat. Open Waypoints to move its points in world-space metres or adjust their times relative to entry. With multiple points, a new waypoint splits the longest segment in time. Changing duration scales the waypoint times along the path. Play run follows the whole path once at its chosen entry beat. Show closest pass seeks to the sampled time with the smallest gap. Loop effect returns to the formation's own period. Sweeping the entry phase or choosing the widest sampled entry sets the departure phase inside one period.

Each colored bar summarizes the probes for a sampled entry phase. A green bar means all its probes found a positive gap. A contact can occur between samples. To verify a candidate at higher resolution, save both JSON files and run `utsuroi sweep SCORE_FILE RUNNER_FILE`. The Studio graph is a quick preview of candidates, while the CLI can provide clearance bounds over intervals. For dense scores, Studio reduces the number of drawn beads and phase probes to keep editing responsive. Clearance probes evaluate every bead at each sampled beat.

## Files

Save score writes the flat JSON consumed by `utsuroi sample` and `utsuroi sweep`. It includes formation parameters and all strand and bead delays. Save path writes runner JSON in the form below. Path files use absolute beats, including the entry offset. A single waypoint describes a stationary sample.

```json
{
  "radius": 0.2,
  "waypoints": [
    { "beat": 1, "position": [-5, 0, 0] },
    { "beat": 5, "position": [5, 0, 0] }
  ]
}
```

PNG captures the current formation at the playhead, with trails if enabled, on a transparent background. The camera controls the framing. The PNG contains the active formation B in comparison mode.

## 日本語

[`studio/index.html`](../studio/index.html) をブラウザーで開き、右上の「日本語」を選びます。ネット接続は不要です。

- 軌道を選び、「形」で半径や周期、位相を調整します。粒をクリックすると再生が止まり、「時間差」で束全体と粒一つの遅延を編集できます。正の値を入れると、その粒が同じ場所を通る時刻が遅くなります。
- 「比較」では、基準 A と現在のスコア B を同じ視点と時刻で見比べられます。「形」から現在のスコアを次の基準 A にできます。
- 「走路」で走者の半径、出発時刻、経由点を調整できます。グラフは、出発位相ごとに走行中の隙間を調べた結果です。緑はサンプルした時点に隙間があったことを示します。時点と時点の間も調べるには、スコアと走路を JSON で保存して `utsuroi sweep SCORE_FILE RUNNER_FILE` に渡します。
- 「PNG」で、現在の視点と再生位置にあるエフェクトを背景が透明な画像として保存できます。
- 軌道一覧の「1万枚の花弁」を開き、「時間差」で選択中の束の遅延に `0.5` を入力します。「束を単独表示」でその一枚だけを確認できます。スコアを保存し直すと、その束の遅延を次回も編集できます。
- 「連番」で区間・枚数・解像度を指定し、スライダーで各フレームを試せます。「連番を ZIP で保存」で透過 PNG と撮影条件がまとまります。終了拍は含まず、一周期のループで先頭が重複しません。書き出し中は一時停止、再開、中止ができます。
