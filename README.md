# dharmagg

DHARMa の標準的なモデル診断図を ggplot2 で描画する R パッケージです。
`DHARMa::simulateResiduals()` で作成済みの残差オブジェクトを使い、左に一様分布の Q–Q プロット、右に予測値に対する残差を表示します。
残差の計算と診断検定には DHARMa を使います。

## インストール

リポジトリをクローンし、リポジトリ直下を作業ディレクトリとして R で実行します。

```r
devtools::install()
```

## 使い方

```r
library(dharmagg)

model <- lm(mpg ~ wt, data = mtcars)
simulation <- DHARMa::simulateResiduals(model)

gg_dharma(simulation)
gg_dharma(simulation, mode = "dark")
```

`gg_dharma()` は左右のパネルを結合した patchwork オブジェクトを返します。
ライトモードが既定です。

| 関数 | 描画内容 |
| --- | --- |
| `gg_dharma_qq()` | 一様分布の Q–Q プロットと、一様性、分散、外れ値の検定結果 |
| `gg_dharma_residuals()` | 予測値に対する残差の散布図、箱ひげ図、または大標本での密度表示 |

各パネルを個別に描く関数は `ggplot` オブジェクトを返し、どちらも `mode = "dark"` を指定できます。
箱ひげ図では、予測値のグループに一意に対応づけられる場合に元のカテゴリ名を表示します。
文字は marquee で描画し、Arial が利用できない環境では `sans` を使います。

## ライセンス

[GPL 第3版以降](LICENSE)。
