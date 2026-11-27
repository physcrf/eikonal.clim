# CLIM 设备能力矩阵（CD1）

> 状态：in-progress（2026-11-27 基线）。记录 `eikonal.clim` 当前**已有**的设备能力、
> 缺口与对应的测试；CD1 的 WP1–WP8 以本表为验收底稿，完成后把状态改成 current。
> 目标与工作包见 [eikonal tasks/CD1](../../eikonal/documentation/tasks/CD1-clim-device-capabilities.md)。
> 本表只描述设备，不描述 `.eikon`/SVG/PDF；编码与页面归 `eikonal.export`。

## 0. 怎么复现

离屏设备就是现有的 raster-image 后端，不需要窗口：

```lisp
(clime:with-output-to-drawing-stream (stream :raster :pattern :width 800 :height 600)
  (eikonal.clim:draw-line* stream 10 10 200 10
                           :line-style (eikonal.clim:make-line-style
                                        :thickness 2 :dashes '(8 8))))
;; => 返回一个 image pattern；pattern-array 里是 32 位 ARGB
```

像素读法：`(eikonal.clim.internals::pattern-array image)` → `(aref array y x)`，
A/R/G/B 依次在高到低 8 位；背景是不透明白。

## 1. 基线（2026-11-27，raster-image 离屏；soft/hw 共用 render medium）

| 原语 | 现状 | 证据 / 缺口 |
| :--- | :--- | :--- |
| 实心矩形/多边形填充 | ✅ | `draw-rectangle* :filled t`，2× 缩放后 bbox/面积按 4× 增长 |
| 描边 + 厚度 | ✅ | `draw-line* :line-style (:thickness 12)`，12px 宽的带 |
| dash 切分 | ✅ | `:dashes '(8 8)` 在 190px 线上得到 12 段（>1，gap 可见） |
| cap（butt/round/square） | ✅ | butt bbox 20..59，round/square 14..65；round 与 square 的墨量不同（612 vs 624） |
| join（miter/bevel/round） | ✅（实现已在 `stroke-path`） | 与 dash 同一条 `paths:stroke-path` 路径；待补 golden |
| 裁剪（嵌套） | ✅ | 外层 0..100 + 内层 20..60，只有内层有墨；外层像素保持背景 |
| 变换后 region 的绘制 | ✅ | 剪切/旋转的矩形 bbox 与矩阵一致 |
| 文字：纯平移 | ✅ | `draw-text*` fast path（每个字形 stencil 直接贴） |
| 文字：旋转（toward 方向） | ✅ | `:toward-x/:toward-y` 旋转 30°，bbox 与旋转一致 |
| 文字：缩放 | ✅（需 `:transform-glyphs t`） | 1.5× 下 bbox 宽度 17→26、墨量 122→278（≈1.5²） |
| 文字：剪切（medium matrix） | ❌ **缺口** | `with-drawing-options (:transformation 剪切)` + `:transform-glyphs t` 仍是未剪切字形；`text-transformation` 在 `transform-coordinates-mixin` 的 `:around` 里拿不到原矩阵 |
| 图片 pattern 的旋转/剪切 | ❌ **缺口** | 20×20 图片 sheared 后 bbox 仍 20×27（未剪切）；rotate 30° 也不完整 |
| 离屏尺寸/缩放 | ✅ | 同一矩形 1×/2× 渲染，bbox/墨量按 4× |
| 背景/alpha | ✅ | `make-raster-device :background`（含 `+transparent-ink+` → alpha 0）；`device-clear :ink` |
| 字体回退链 | ⚠️ 单级 | FreeType 主字体缺字 → `*truetype-fallback-font-pathname*`（zpb-ttf）一级；没有按脚本的多级链 |
| 设备协议 | ✅（WP6） | `silex/drawing/device.lisp`：begin/end、clear、pixel access、scale、image；raster 实现见下。录制入口保留，未实现时显式报 `device-recording-unsupported` |

## 2. 已确认的缺口与计划

### 2.1 文字/图片的仿射变换（WP1）

两条渲染路径：

- **fast**：`draw-glyphs/fast` 直接贴字形 stencil，只支持平移；
- **ugly**：`draw-glyphs/ugly` 把整串渲染成一张 pixmap，再 `draw-design` 一个
  transformed pattern。raster 后端的 pattern 填充（`with-brushes` 的
  `%rgba-pattern` 分支）按目标像素索引 pattern 数组，**只近似平移/缩放**，
  旋转和剪切丢失。

文字矩阵还缺一步：`medium-draw-text* :around ((medium transform-coordinates-mixin))`
在把坐标变换到设备空间后把 medium transformation 重置为 identity；
`text-transformation` 随后用 `medium-device-transformation` 只能看到 identity，
所以 medium 矩阵（剪切/缩放）从来不是字形变换的一部分。旋转能用只是因为
`toward` 方向已经变成设备坐标，旋转角是从方向反推的。

计划（WP1）：

1. 在 `medium-draw-text* :around` 里把**重置前**的 device transformation 绑进
   `*medium-draw-text-transformation*`；`text-transformation` 在
   `transform-glyphs` 为真时用它而不是重置后的 identity。
2. 非平移变换不再走整串 pixmap；按 `(font, code, size, quantized-matrix)` 缓存
   变换后的字形 pixmap（或走字形轮廓的 AA 光栅化），逐字贴到设备坐标。
3. 图片 pattern 的仿射采样同样需要修（或明确只支持轴对齐，导出层绕开）。

### 2.2 离屏设备 API（WP4）

已完成：`make-raster-device :width :height :scale :background` 返回一个持久设备；
`device-medium` 是长期存在的 engrafted medium，`device-clear`、`device-pixel`
（物理像素、可 `setf`）、`device-end`（快照 + 拆端口）都可用。透明底用
`+transparent-ink+`。`with-output-to-drawing-stream` 仍保留为一次性入口。

仍待补：与窗口（sdl2 soft/hw）同一内容的 2× 逐像素对比测试（AA 容差）；
设备目前不带窗口后端的录制。

### 2.3 设备协议（WP6）

已完成：`silex/drawing/device.lisp` 定义 `device` 类与 begin/end/clear/pixel/
scale/image 协议；raster-image 的 `raster-device` 是第一个实现。录制入口
（`device-start/stop-recording`、`device-recording-p`）已保留，未实现时显式
报 `device-recording-unsupported`（CD1 §9 开放问题 4 仍按「先留协议」处理）。

### 2.4 字体回退（WP5）

FreeType 主字体缺字时只有一条 zpb-ttf 回退；没有 CJK/希腊/数学符号/emoji
的脚本链与度量策略。需要先定「按码点表还是脚本链」（CD1 §9 开放问题 2）。

## 3. 测试

- 现有：`eikonal.clim/test` 2101 项、`eikonal.clim.raster-image/test` 15 项，
  两个已知红已在 WP8 修掉（见 HX1 之后的提交）。
- 待补：`check-clim-capabilities` 风格的原语 golden（dash/cap/join、嵌套裁剪、
  1×/2× 一致性、旋转/缩放/剪切文字、图片仿射）。
- 临时探针（不提交）在 `.hx1-logs/cap-probe.lisp`；本表的数字来自它。
