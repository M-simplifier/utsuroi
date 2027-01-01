# うつろい · Utsuroi

[試写室を開く](https://m-simplifier.github.io/utsuroi/studio/?lang=ja&form=bloom) · [公式ページ](https://m-simplifier.github.io/utsuroi/?lang=ja) · [Windows x64 版とソース](https://github.com/M-simplifier/utsuroi/releases/latest) · [English](README.md)

384粒の光がつくる花を、上から下へ飛び抜ける。最初の一拍に合わせて飛び込むと、花びらに当たります。花の動きだけを0.28拍進めると、同じ軌道ですり抜けられます。[花の開く時刻を変えてみる](https://m-simplifier.github.io/utsuroi/?lang=ja#passage)

うつろいは、立体の動きや光をつくる純粋 Haskell ライブラリと試写室です。動きを一度書けば、描画、残像、接触の調査に同じ軌道を使えます。接触したら何が起きるかはゲームで決められます。

## 花びらを一枚だけ遅らせる

[花の試写室](https://m-simplifier.github.io/utsuroi/studio/?lang=ja&form=bloom)を開きます。手元で使うなら、配布 ZIP を展開して `studio/index.html` を開き、「花弁」を選びます。インストールもアカウントも不要です。

1. 光の粒を選ぶと時間が止まります。「束の遅延」を 0.5 にすると、選んだ花びらの動きが半拍遅れます。
2. 「粒の遅延」に 0.125 を入れます。その一粒だけがさらに八分の一拍遅れます。
3. 「比較」を押して境界線を動かし、同じ時刻で見比べてください。視点を回したり、残像を消したりできます。
4. 「スコアを保存」で編集できる JSON が手元に残ります。「PNG」で背景が透明な一枚を書き出せます。

[1万枚の花びらを開く](https://m-simplifier.github.io/utsuroi/studio/?lang=ja&study=petals)と、6万粒の中から選んだ一枚を「束を単独表示」で取り出せます。「連番」では、区間と枚数を指定して透明な背景の PNG を ZIP にまとめられます。[試写室の操作ガイド](docs/studio.md)

## いつ飛び込めるか調べる

[作例の走路を開く](https://m-simplifier.github.io/utsuroi/studio/?lang=ja&study=dive&entry=0.28)と、走者の大きさや道筋を変えられます。試写室のグラフは時刻を飛び飛びに調べた目安で、粒が多いときは描画も間引きます。時刻と時刻の間を含めて調べるには、配布フォルダーで PowerShell から次を実行します。

~~~powershell
.\utsuroi.exe windows examples/dive.json examples/dive-runner.json 0 1 7 examples/dive-options.json
~~~

この例では、花の開始位相が 0.203125〜0.359375 拍なら通過できます。境界付近には判定がつかなかった範囲も残ります。走者を折れ線に沿って動く球として、曲線を描くすべての粒との距離を調べます。浮動小数点計算には誤差の余裕を取っています。その動きをプレイヤーが実際にできるかは、ゲームで試してください。[計算の根拠と限界](docs/clearance.md)

コマンドラインツールは未署名です。展開した `libgmp-10.dll` を実行ファイルと同じフォルダーに置いてください。AI と制作するときは、MCP クライアントから `utsuroi.exe` を引数 `mcp` で起動できます。計算そのものは言語モデルを使わずに進みます。[コマンドと JSON の形式](docs/cli.md)

## ふたつの走路を同時に開ける

動かしてよい花びらと、試してよい時間差を先に決めます。その中で変更する花びらが一番少ない組み合わせを探し、同じ枚数なら動かす時間の合計を小さくします。[花の作例](examples/Retiming.hs)では、0番の花びらだけを四分の一拍早めると、ふたつの走路にそれぞれ約 0.1506 m、0.3464 m 以上の隙間ができます。その花びらにあった一粒だけの遅延も残ります。

次のコマンドでは、二つの束を動かす必要がある別の形を試せます。最後にスコア全体と全走路を再検査します。判定がつかない組み合わせが残り、最小と確かめられない場合も区別します。[逆算の仕組み](docs/retiming.md)

~~~powershell
.\utsuroi.exe retime examples/retime-score.json examples/retime-paths.json
~~~

## Haskell で組み込む

~~~haskell
import qualified Utsuroi as U
import qualified Utsuroi.Cue as C

main :: IO ()
main = do
  let flower = U.delayStrand 3 0.5 U.bloom
  cue <- either fail pure (C.cue flower C.Solid 4 2 8 1)
  print (C.stageAt cue 3, length (filter C.solid (C.lights cue 4)))
  print (U.atKey flower (U.Key 3 12) 1.25)
~~~

単位はメートルと拍。Y が上の右手系で、束と粒の番号は 0 から数えます。上の例では4枚目の花びらが半拍遅れます。2拍目に予告が始まり、4拍目から8拍のあいだ芯に触れられます。最後の1拍には光だけが残ります。

| つくりたいもの | 作例と解説 |
| --- | --- |
| 扇、光の幕、光跡、予告、描画量の調整 | [ゲームで使う](docs/runtime.md) |
| 周回の境目をまたぐ球の接触、近くの粒の絞り込み | [5時刻の位置を使った探索](docs/contact.md) |
| 何千粒もの光の波に動く抜け道をつくり、粒と走者の接触を調べる | [光の波と隙間の保証](docs/wave.md) |
| 光の粒に乗って移動する。粒を描く式から足元の高さ・傾き・速度を求める | [波に乗る](docs/sheet.md#日本語で試す) |
| 遠くの格子のちらつきを抑え、見る角度でガラスの縁の色を変える | [細線の面積と彩光](docs/optics.md) |
| 正百二十胞体の600頂点を回し、断面を通る光の粒を追う | [四次元の断面を動かす](docs/polytope.md) |
| 渦をつくり、火の粉や水の粒を流す | [非圧縮の流れ](docs/flow.md) |
| 魚のひれを離れた光、順にほどける種 | [現象の合成](docs/phenomena.md) |
| 曲面を渡る光、ねじれを抑えたリボン | [自動微分と形の設計](docs/geometry.md) |
| テンポの変化をまたぐ演出 | [ゲームの刻み・音声・Aya との同期](docs/clock.md) |
| GPU で動く立体や光のにじみ | [HGIO と Vulkan の作例](docs/hgio.md) |

試写室と JSON が扱うのは4種類の基本形です。独自の数式、運動、シェーダーは Haskell で記述します。HGIO の作例には Windows x64 と Vulkan が必要です。

GHC 9.6.7 と 9.14.1 で検査しています。Windows の LLVM が日本語パスで失敗する場合は半角英数字だけの短い場所でビルドしてください。

~~~sh
cabal build all
cabal test all
cabal run exe:utsuroi -- sample examples/dive.json 0.28 3 12
cabal run exe:silk -- knot.svg 2
~~~

[MIT ライセンス](LICENSE) · [同梱物の通知](licenses/README.md) · [ご意見の送り方](CONTRIBUTING.md)。開発には AI を活用しています。質問や要望、不具合報告は Issues へどうぞ。実装と保守は開発チームが行います。0.x の間は API が変わることがあります。
