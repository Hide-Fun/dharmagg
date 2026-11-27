# dharmagg

[English](README.md)

DHARMa の標準的なモデル診断図を ggplot2 で描画する R パッケージです。
`DHARMa::simulateResiduals()` で作成済みの残差オブジェクトを使い、左に一様分布の Q–Q プロット、右に予測値に対する残差を表示します。
残差の計算と診断検定には DHARMa を使います。

## 描画例

各行では、同じ残差オブジェクトを **ライト（左）** と **ダーク（右）** で描画しています。

| 残差パネル | ライトとダークの比較 |
| --- | --- |
| 散布図（`mtcars`） | ![散布図のライトとダークの比較](docs/figures/scatter-light-dark.png) |
| 箱ひげ図（`iris`） | ![箱ひげ図のライトとダークの比較](docs/figures/boxplot-light-dark.png) |
| 密度表示（10,001 件の模擬データ） | ![密度表示のライトとダークの比較](docs/figures/density-light-dark.png) |

## インストール

remotes を使って GitHub から直接インストールします。

```r
remotes::install_github("Hide-Fun/dharmagg")
```

remotes が未導入の場合は、`install.packages("remotes")` でインストールします。
リポジトリが非公開の間は、読み取り権限のある GitHub トークンを環境変数 `GITHUB_PAT` に設定してから実行します。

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
