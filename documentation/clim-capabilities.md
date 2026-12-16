# CLIM 设备能力矩阵（CD1）

> 状态：current（2026-11-27 完成；SDL3 测试与默认切换 2026-12-16）。记录 `eikonal.clim` 当前**已有**的设备能力、
> 缺口与对应的测试。CD1 的 WP1–WP8 已合并（`ca6f264`），后续修复见 `ebe5dc5`。
> 目标、工作包与最终结果见
> [archive/CD1](../../eikonal/documentation/archive/2026-11-archive-batch5.tar.gz)。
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

## 1. 当前能力（2026-11-27 实测，raster-image 离屏；soft/hw 共用 render medium）

| 原语 | 现状 | 证据 / 缺口 |
| :--- | :--- | :--- |
| 实心矩形/多边形填充 | ✅ | `draw-rectangle* :filled t`，2× 缩放后 bbox/面积按 4× 增长 |
| 描边 + 厚度 | ✅ | `draw-line* :line-style (:thickness 12)`，12px 宽的带 |
| dash 切分 | ✅（测试 `line.dashes`） | `:dashes '(8 8)` 在 190px 线上得到 12 段（>1，gap 可见）；设备行扫描断言 >3 段且墨量 < 线长 |
| cap（butt/round/square） | ✅（测试 `line.caps`） | butt bbox 20..59，round/square 14..65；round 与 square 的墨量不同（612 vs 624）；测试断言 round 在两端都超出 butt |
| join（miter/bevel/round） | ✅（测试 `line.joins`） | 开口折线 12pt：miter 墨量 1150、round 1138；之前测到相同是因为把 `closed`/`filled` 当位置参数传（它们是关键字选项，默认都填 T），实际画成了填充多边形 |
| 嵌套 sheet 变换缓存 | ✅（测试 `sheet.transformation-cache`） | 移动 middle pane（scale 2 → translate 5,5）后子 stream 的 `sheet-device-transformation` 原点依次是 (20,40)、(15,25) |
| medium clip 缓存 | ✅（测试 `sheet.medium-clipping-cache`） | 改 `medium-clipping-region` 后 `sheet-device-region` 失效重算：10×10 → 50×50 |
| 裁剪（嵌套） | ✅（测试 `clip.medium-level`） | 外层 0..100 + 内层 20..60，只有内层有墨；`MEDIUM-DEVICE-REGION` 现在会与 medium 自己的 clipping region 求交（之前直接用 `sheet-device-region`，medium 级 clip 被忽略） |
| 变换后 region 的绘制 | ✅ | 剪切/旋转的矩形 bbox 与矩阵一致 |
| 文字：纯平移 | ✅ | `draw-text*` fast path（每个字形 stencil 直接贴） |
| 文字：旋转（toward 方向） | ✅ | `:toward-x/:toward-y` 旋转，bbox 与旋转一致 |
| 文字：缩放 | ✅（WP1，`transform-glyphs t`） | 1.5× 下 bbox 宽度 17→26、墨量 122→357 |
| 文字：剪切（medium matrix） | ✅（WP1） | `:transform-glyphs t` 时把 medium 矩阵合成进字形变换，再按 `(font, code, direction, matrix)` 缓存逐字变换后的 alpha mask；3pt 剪切下墨盒变宽（宽 10→13） |
| 文字：性能 | ✅（WP1） | 800×600 离屏、300 次 “Ag”：平移 0.67ms/次、旋转 0.08ms/次、1.5× 缩放 0.023ms/次（远低于 ≤1.5× 预算） |
| 窗口帧与离屏设备一致 | ✅（SDL2/SDL3 测试 `test-device-comparison`） | 同一场景画在 SDL2/SDL3 软/硬渲染窗口与 raster 设备上，104 个采样点逐点比较：soft 与 hard 均 mean diff 0.00、104/104 在容差内 |
| 1×/2× 设备一致性 | ✅（测试 `device.scale-1x-2x`） | 同一场景在 1× 与 2× 设备上渲染后，逐像素（2×2 块平均）平均差 7.04/255、大差异像素 5.05%；文字/虚线 AA 分辨率不同，容差 mean<10、big<8% |
| 图片 pattern 的旋转/剪切 | ❌ 仍缺 | 20×20 图片 sheared 后 bbox 仍 20×27；文字不再依赖它（WP1 走字形 mask），导出层若要变换任意图片需另补仿射采样 |
| 离屏尺寸/缩放 | ✅ | 同一矩形 1×/2× 渲染，bbox/墨量按 4× |
| 背景/alpha | ✅ | `make-raster-device :background`（含 `+transparent-ink+` → alpha 0）；`device-clear :ink` |
| 字体回退链 | ✅（WP5，测试 `fonts.fallback-chain`） | 三级有序链：zpb 主字体 → `*fallback-font-pathname*`/`*fallback-font-pathnames*`（zpb .ttf）；zpb 主字体 → `*freetype-fallback-font-source*`/`*freetype-fallback-font-sources*`（FreeType 脸）；FreeType 主字体 → `*truetype-fallback-font-pathname*`/`*truetype-fallback-font-pathnames*`。首个有该字形的字体胜出；单变量仍是链首，旧配置不变 |
| 设备协议 | ✅（WP6） | `silex/drawing/device.lisp`：begin/end、clear、pixel access、scale、image；raster 实现见下。录制入口保留，未实现时显式报 `device-recording-unsupported` |

## 2. 缺口与实现记录

> **2026-12-11 现状核对**：图片 pattern 的旋转/剪切仍**不支持**（只保证轴对齐；
> 导出层若需要任意图片变换，当前没有可用的仿射采样，需要另补）；device recording
> 仍是「协议在、实现未做」，调用即显式报 `device-recording-unsupported`；拖拽
> translator 仍未单独验证（点击/accept 由 `eikonal/dev/probes/check-surface-accept.lisp`
> 10/0 覆盖，拖拽不在其中）。字体回退链已由 eikonal 侧迁移到多级列表（见 §2.4）。


### 2.1 文字/图片的仿射变换（WP1）

WP1 之前有两条路径；`ugly` 已删除，`fast` 仍是平移文字走的路径：

- **fast**：`draw-glyphs/fast` 直接贴字形 stencil，只支持平移；
- **ugly（已删除）**：`draw-glyphs/ugly` 把整串渲染成一张 pixmap，再 `draw-design`
  一个 transformed pattern。raster 后端的 pattern 填充（`with-brushes` 的
  `%rgba-pattern` 分支）按目标像素索引 pattern 数组，**只近似平移/缩放**，
  旋转和剪切丢失。

WP1 之前文字矩阵还缺一步：`medium-draw-text* :around ((medium transform-coordinates-mixin))`
在把坐标变换到设备空间后把 medium transformation 重置为 identity；
`text-transformation` 随后用 `medium-device-transformation` 只能看到 identity，
所以 medium 矩阵（剪切/缩放）从来不是字形变换的一部分。旋转能用只是因为
`toward` 方向已经变成设备坐标，旋转角是从方向反推的。

**已落地（WP1）**：

1. `TEXT-TRANSFORMATION` 拆出 `TEXT-LOCAL-TRANSFORMATION`（字形局部平移/旋转）；
   `TRANSFORM-GLYPHS` 为真时，render medium 用
   `medium-transformation ∘ text-local-transformation`，矩阵不再在
   `medium-device-transformation` 里丢失。
2. 非平移文字不再走整串 pixmap。新增 `draw-glyphs/affine`：逐字取 alpha
   stencil，用 2×2 矩阵的逆映射做双线性采样，得到设备空间的 mask，再按
   `fill-image-mask` 贴到整数位置。mask 按
   `(font, code, direction, quantized-matrix)` 缓存（medium 上的
   `%affine-glyph-cache`；普通 `eq` 哈希表，随 medium 生命周期回收，同一
   medium 上字体×矩阵组合多了不会淘汰）。平移仍走原来的 stencil fast path。
3. 图片 pattern 的仿射采样仍不支持；文字已经绕开它，导出层若要旋转/剪切
   任意图片需另做（或明确只支持轴对齐）。

### 2.2 离屏设备 API（WP4）

已完成：`make-raster-device :width :height :scale :background` 返回一个持久设备；
`device-medium` 是长期存在的 engrafted medium，`device-clear`、`device-pixel`
（物理像素、可 `setf`）、`device-end`（快照 + 拆端口）都可用。透明底用
`+transparent-ink+`。`with-output-to-drawing-stream` 仍保留为一次性入口。

窗口对比已完成：SDL2/SDL3 测试 `test-device-comparison` 把同一场景画在 soft/hw
窗口与 raster 设备上，104 个采样点 mean diff 0.00；SDL3 后端的同一测试
也通过（2026-12-16，179/179，offscreen/X11/Wayland）。1×/2× 一致性见
`device.scale-1x-2x`（mean 7.04/255，AA 容差内）。设备目前不带窗口后端的录制。

### 2.3 设备协议（WP6）

已完成：`silex/drawing/device.lisp` 定义 `device` 类与 begin/end/clear/pixel/
scale/image 协议；raster-image 的 `raster-device` 是第一个实现。录制入口
（`device-start/stop-recording`、`device-recording-p`）已保留，未实现时显式
报 `device-recording-unsupported`（CD1 §9 开放问题 4 仍按「先留协议」处理）。

### 2.4 字体回退（WP5）

**已落地**：三个方向都改成有序列表（保留单变量为链首），`font-generate-glyph`
与 `glyph-source` 逐项尝试，第一个存在该字形的字体胜出；回退字形按
`主字体 units/em ÷ 回退字体 units/em` 缩放，基线一致，行高仍取主字体的
ascent/descent（`text-style-ascent/descent` 不变）。测试 `fonts.fallback-chain`：
DejaVu 主字体缺「中」，链 `[DejaVu, Noto CJK face 7]` 中第二个字体提供字形，
且不改变主字体度量；只放 DejaVu 时形状与无回退相同。

**应用配置（2026-12-10，CG4.5 已迁移）**：`eikonal` 的
`code/gui/clim-esa/base/cjk-font.lisp` 现在装的是多级链：zpb-ttf 主字体的
`*truetype-fallback-font-pathnames*` 依次是 DejaVu Sans Mono → Noto Sans Symbols2
→ Symbola；zpb 主字体的 FreeType 链依次是 Noto Sans CJK SC → Noto Sans Symbols2
→ Symbola → emoji；emoji 安装只追加、不覆盖 CJK/符号级。旧单变量
（`*truetype-fallback-font-pathname*` / `*freetype-fallback-font-source*`）仍是
链首别名。手动探针 `eikonal/dev/probes/check-font-fallback.lisp` 9/0。

### 2.5 投影运行时（CG6，2026-12-12）

不是设备能力，而是「一块 pane 怎么被重画/装饰/命中」的运行时；放在这里是因为它和
medium/clip/port 直接相邻。

- **damage 队列**（`silex/windowing/damage.lisp`）：`queue-repaint`（standard
  mixin）、`damage-sheet`（pane 局部 region）、`repaint-sheet-region`（sheet 局部）、
  `repaint-region`、`flush-damage`、per-sheet paint lock。worker 只入队；绘制只在
  frame 线程；clip 在 `:record nil` 之后设置；擦底用 `medium-background`；1px 余量
  保留。CLIM 自己的 `eikonal.clim/test` 有四个 CG6 用例；eikonal 侧
  `check-clim-damage` 12/0、`check-clim-repaint-contract` 11/0。
- **projection-pane**（`toolkits/clim/panes/projection.lisp`）：`projection-revision`/
  `layout`/`content-region`/`caret-region`/`draw`/`hit-test`/`position-region`/
  `ensure-visible`；`projection-pane-mixin` 只加 `handle-repaint :around`，不改
  `redisplay`。fake list view `check-clim-projection` 18/0。
- **decoration**（`toolkits/clim/extended-output/decoration.lisp`）：按 role 层序的
  transient 记录；`note-decoration`/`clear-decoration`/`invalidate-decoration`/
  `set-pane-decorations`/`pane-decorations`；旧/新矩形都 damage；selection 是
  under 层（正文前）、caret/preedit 是 over 层（正文后）；caret decoration 自动
  触发 IME 锚点；`repaint-overlay-layer` 在 decoration 之后画视口浮层。
  `check-clim-decoration` 10/0，eikonal `check-caret-records` 16/0。
- **interaction target**（`toolkits/clim/extended-input/interaction.lisp`）：opaque
  `interaction-target`；presentation 优先，其次 `dispatch-target-gesture`，最后
  `:passthrough`。`check-clim-interaction` 11/0。
- **focus routing**（`toolkits/clim/frames/public-api.lisp`）：
  `activate-sheet-input-focus`/`deactivate-sheet-input-focus`/`current-input-focus`；
  port lock 内 read/modify/write；不改 `*input-context*`。`check-clim-focus-api` 8/0。
- **临时裁剪**：`with-drawing-clip`/`call-with-drawing-clip` 是应用画组合串/装饰层
  时的公共入口；eikonal 已不再直接碰 `with-sheet-medium`/`medium-clipping-region`
  （`check-clim-boundary.py` 计数 0）。
- **eikonal 对接**（2026-12-12）：caret/selection 已迁 decoration；`records` 报告
  同时列 history highlights 与 decoration；`projection-hit-test` 返回 interaction
  target，指针按下走 `dispatch-interaction-target`（presentation 优先）。

## 3. 测试

- 现有：`eikonal.clim/test` 2236/2236（含 CG6 五个用例）、`eikonal.clim.raster-image/test` 81/81、
  `eikonal.clim.sdl2/test` 139/139（offscreen），全部 0 失败；两个已知红已在
  WP8 修掉（见 HX1 之后的提交）。
- SDL3 新增（2026-12-16）：`eikonal.clim.sdl3.ffi/test` 44/44、
  `eikonal.clim.sdl3/test` 179/179（offscreen/X11/Wayland，含强制 2x HiDPI
  与 scale/pixel-size 事件测试），全部 0 失败；
  SDL3 是默认后端，SDL2 保留为显式回退。
- 手动审计：`eikonal/dev/probes/check-clim-capabilities.lisp`（20 项，0 失败）
  覆盖离屏设备、dash/cap/join、嵌套裁剪、1×/2×、旋转/缩放/剪切文字；图片
  pattern 的仿射仍缺（§2.1），没有 golden。
- 临时探针（不提交）在 `.hx1-logs/cap-probe.lisp`；本表的数字来自它。
