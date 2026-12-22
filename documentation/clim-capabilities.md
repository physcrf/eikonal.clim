# CLIM 设备能力矩阵（CD1）

> 状态：current。本页记录 `eikonal.clim` 当前已有/缺失的设备能力及对应测试；
> CD1 的 WP1–WP8 已合并。本表只描述设备；`.eikon` 序列化归 `eikonal.eikon`，
> PNG/SVG/LaTeX 导出归 `eikonal.export`，原生 PDF 导出归 `eikonal.pdf`。

## 0. 复现

离屏设备就是现有的 raster-image 后端，不需要窗口：

```lisp
(clime:with-output-to-drawing-stream (stream :raster :pattern :width 800 :height 600)
  (eikonal.clim:draw-line* stream 10 10 200 10))
;; pattern-array 中是 32 位 ARGB；读取 (eikonal.clim.internals::pattern-array image) 后 (aref array y x)
```

背景是不透明白；`make-raster-device :background +transparent-ink+` 可得透明底。

## 1. 当前能力（raster-image 离屏；soft/hw 共用 render medium）

| 能力 | 现状 | 证据 / 说明 |
| --- | --- | --- |
| 实心矩形/多边形、描边与厚度 | ✅ | `draw-rectangle* :filled t`；`draw-line*` 厚度 |
| dash、cap（butt/round/square）、join（miter/bevel/round） | ✅ | 测试 `line.dashes`/`line.caps`/`line.joins` |
| 嵌套 sheet 变换缓存、medium clip 缓存 | ✅ | 测试 `sheet.transformation-cache`、`sheet.medium-clipping-cache` |
| 嵌套裁剪 | ✅ | 测试 `clip.medium-level`；medium 级 clip 生效 |
| 变换后 region 绘制 | ✅ | 剪切/旋转矩形 bbox 与矩阵一致 |
| 文字平移、旋转、缩放、剪切 | ✅ | 纯平移走字形 stencil fast path；`transform-glyphs t` 支持旋转、缩放和 medium 矩阵剪切 |
| 窗口/离屏、1×/2× 一致 | ✅ | `test-device-comparison`（104 点 mean diff 0.00）、`device.scale-1x-2x`（平均差 7.04/255，AA 容差内） |
| 图片 pattern 旋转/剪切 | ❌ | 仅保证轴对齐；文字已改走字形 mask，导出层若需任意图片仿射需另补采样 |
| 离屏尺寸/缩放、背景/alpha | ✅ | 1×/2× bbox/墨量按 4×；`make-raster-device :background`（含 `+transparent-ink+` → alpha 0）；`device-clear :ink` |
| 字体回退链 | ✅ | 三级有序链，首含字形的字体胜出；测试 `fonts.fallback-chain` |
| 设备协议 | ✅ | `silex/drawing/device.lisp`：begin/end、clear、pixel、scale、image；录制入口保留，未实现时显式报 `device-recording-unsupported` |

## 2. 缺口与实现边界

当前缺口：

- 图片 pattern 只支持轴对齐；导出层若需任意图片变换，当前没有可用的仿射采样，需另补。
- device recording 协议在、实现未做，调用即显式报 `device-recording-unsupported`。
- 拖拽 translator 未单独验证（点击/accept 由 `../../eikonal/dev/probes/check-surface-accept.lisp` 覆盖）。
- 字体回退链已迁移到多级列表（见 §2.4）。

### 2.1 文字/图片的仿射变换

平移走 `draw-glyphs/fast` 的字形 stencil fast path；非平移走 `draw-glyphs/affine`，
逐字取 alpha stencil 做逆矩阵双线性采样，mask 按 `(font, code, direction,
quantized-matrix)` 缓存在 medium 上。`transform-glyphs` 为真时 render medium 合成
`medium-transformation ∘ text-local-transformation`；旧整串 pixmap 路径已删除。
图片 pattern 的仿射采样仍不支持；导出层需旋转/剪切任意图片时另补。

### 2.2 离屏设备 API

`make-raster-device :width :height :scale :background` 返回持久设备；`device-medium`
是长期存在的 engrafted medium；`device-clear`/`device-pixel`（物理像素，可 `setf`）/
`device-end`（快照 + 拆端口）可用。`with-output-to-drawing-stream` 是一次性入口；
设备不带窗口后端的录制。

### 2.3 设备协议

`silex/drawing/device.lisp` 定义 device 类与 begin/end/clear/pixel/scale/image
协议；`raster-device` 是第一个实现。录制入口
（`device-start/stop-recording`、`device-recording-p`）保留；当前按“先留协议”处理。

### 2.4 字体回退

三个方向都改成有序列表（单变量保留为链首），`font-generate-glyph` 与
`glyph-source` 逐项尝试，首个有该字形的字体胜出。回退字形按
`主字体 units/em ÷ 回退字体 units/em` 缩放，基线一致，行高仍取主字体的
ascent/descent。测试 `fonts.fallback-chain`：DejaVu 主字体缺「中」，链
`[DejaVu, Noto CJK face 7]` 的第二个字体提供字形且不改主字体度量；只放
DejaVu 时形状与无回退相同。

应用配置在 `../../eikonal/code/gui/clim-esa/base/cjk-font.lisp`：FreeType 主字体
回退 zpb DejaVu Sans Mono → Noto Sans Symbols2 → Symbola；zpb 主字体回退 FreeType
Noto Sans CJK SC → Noto Sans Symbols2 → Symbola → emoji（emoji 只追加）。旧单变量
仍是链首别名；探针 `../../eikonal/dev/probes/check-font-fallback.lisp`。

fontconfig 的**带集合 face index 查询**和 FreeType face 注册/卸载机制在
`extensions/fonts/`：`find-fontconfig-face`（内存缓存、路径失效重查）、
`fontconfig-face-cache-*`、`register-font-face`/`unregister-font-face`、
`install-font-family`/`uninstall-font-family`。应用通过
`*fontconfig-face-cache-write-hook*` 把缓存落到自己的状态目录，CLIM 不知道
eikonal 的状态路径；eikonal 的 `cjk-font.lisp` 只保留默认族名、路径、profile
和落盘文件位置。CLIM 测试 `eikonal.clim.fonts` 覆盖查询缓存、写钩子与 face 注册/
安装语义。

回退链会跳过 `zpb-ttf` 打不开的 OpenType 集合（`.ttc`/`.otc`），把这类文件留给
FreeType 一侧按 face index 处理；`zpb-ttf` 打开失败时关闭自己打开的流，避免缺字形
重试时泄漏文件描述符。

### 2.5 投影运行时（CG6）

与 medium/clip/port 相邻的 pane 重画/装饰/命中运行时：

- **damage 队列**（`silex/windowing/damage.lisp`）：`queue-repaint`、
  `damage-sheet`、`repaint-sheet-region`、`repaint-region`、`flush-damage`、
  per-sheet paint lock；worker 只入队，绘制只在 frame 线程；CLIM 侧有五个 CG6 用例。
- **projection-pane**（`toolkits/clim/panes/projection.lisp`）：
  `projection-revision`/`layout`/`content-region`/`caret-region`/`draw`/`hit-test`/
  `position-region`/`ensure-visible`；`projection-pane-mixin` 只加
  `handle-repaint :around`，不改 `redisplay`。
- **decoration**（`toolkits/clim/extended-output/decoration.lisp`）：
  `note-decoration`/`clear-decoration`/`invalidate-decoration`/
  `set-pane-decorations`/`pane-decorations`；selection 在 under 层，
  caret/preedit 在 over 层；caret decoration 自动触发 IME 锚点。
- **interaction target**（`toolkits/clim/extended-input/interaction.lisp`）：
  presentation 优先，其次 `dispatch-target-gesture`，最后 `:passthrough`。
- **focus routing**（`toolkits/clim/frames/public-api.lisp`）：
  `activate-sheet-input-focus`/`deactivate-sheet-input-focus`/`current-input-focus`；
  port lock 内 read/modify/write，不改 `*input-context*`。
- **重画/输出历史窄公开口**（`toolkits/clim/frames/public-api.lisp`）：
  `clear-output-history`、`stream-updating-record`、`with-output-to-record`、
  `pop-output-dirty-region`、`call-pane-display-function`、
  `frame-highlighted-presentation`、`top-level-sheet-p`；`pane-needs-redisplay`
  维持既有公开面。eikonal 的 GUI 不再直接拼 `EIKONAL.CLIM.INTERNALS::`；
  数学输出记录内部设施与调试布局 dump 的剩余引用作为显式例外记录在 CL1。
- **CLIM 主题**（CL3.1，`toolkits/clim/panes/theming.lisp` 与
  `toolkits/clim/frames/public-api.lisp`）：主题对象/令牌注册表、默认 light
  主题、`pane -> frame -> port -> default -> light` 解析，以及公开
  `define-theme`/`find-theme`/`install-theme`/`theme-p`/`theme-value`/
  `current-theme`/`theme-color`/`theme-size`。push/toggle/check/radio/list/
  option/menu-button/progress 与 `menu-choose` 消费同一组 token；只重画受影响
  frame。CL3.3 起另有 `:dark`、`:contrast` 令牌集；eikonal 的 `theme.lisp`
  把启用的 face 映射成 CLIM 主题并同时装到 frame/port，供弹出菜单与独立对话框
  继承；默认 light 仍是未装主题时的兜底。eikonal 侧的 `:control-height` 几何
  默认值仍待作者看图确认。
- **临时裁剪**：CLIM 提供 `with-drawing-clip`/`call-with-drawing-clip`；eikonal 的 GUI
  面板与 math 子系统不再直接碰 `with-sheet-medium`/`medium-clipping-region`。
  `formula-draw.lisp` 走公开的 `with-drawing-options`/`sheet-medium`，
  `l5-break.lisp` 的裁剪走 `with-drawing-clip`。
- **eikonal 对接**：caret/selection 已迁 decoration；`records` 同时列 history
  highlights 与 decoration；`projection-hit-test` 返回 interaction target，
  指针按下走 `dispatch-interaction-target`。

## 3. 测试

`eikonal.clim/test`、`eikonal.clim.raster-image/test`、`eikonal.clim.sdl3.ffi/test`
与 `eikonal.clim.sdl3/test`（offscreen/X11/Wayland，含强制 2x HiDPI 与
scale/pixel-size 事件）全部通过；SDL3 是唯一窗口后端。命令见
[`../README.md`](../README.md)。

手动审计：`../../eikonal/dev/probes/check-clim-capabilities.lisp`（20 项）
覆盖离屏设备、dash/cap/join、嵌套裁剪、1×/2×、旋转/缩放/剪切文字；图片
pattern 的仿射仍缺（§2.1）。
