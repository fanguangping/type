# led_demo (Longan Nano / GD32VF103CBT6)

Longan Nano 板载 LED（PC13，active-low）最小裸机冒烟示例。

## 目标与行为

- 芯片：GD32VF103CBT6（RV32IMAC）
- Flash：`0x08000000`，128KB
- SRAM：`0x20000000`，32KB；栈顶 `0x20008000`
- 启动后：
  1. 设置栈指针
  2. 向 `0x20000000` 写 SRAM alive marker `0x52563332`（`RV32`）
  3. 使能 GPIOC 时钟，配置 PC13 为 2MHz 推挽输出
  4. PC13 交替输出高/低，驱动板载红色 LED 闪烁
  5. 永不返回（自旋）

当前延时为 `#x100000` 次循环，注释按约 8MHz 时钟估算约 0.5s（亮/灭各约 0.5s，周期约 1s）；实际周期依赖时钟配置。

## 文件

- `kernel.scm` - LED 冒烟源码
- `build.scm` - 构建清单，使用 layout DSL
- `rules-*.scm` - 示例本地规则链
- `build/` - 各阶段 dump

## 构建

在仓库根目录使用 Racket 7.5：

```powershell
& racket example\longan_nano\build-led.rkt
```

构建脚本会按脚本位置定位仓库根目录，不依赖绝对路径。

产物：

- `led_demo.o` - ELF relocatable
- `led_demo.elf` - ELF executable，entry/load 由 layout DSL 指定为 `0x08000000`
- `led_demo.bin` - `wrap-bin` 生成的裸机镜像，DFU 用

## 烧录

`dfu-util` 只接受原始 BIN，不要传 `.elf`：

```powershell
dfu-util -a 0 -s 0x08000000:leave -D example/longan_nano/led_demo/led_demo.bin
```

预期结果：板载红色 LED 大约每秒闪烁一次。

## 校验

`wrap-bin` 直接从 TYPE 构建环境的 `code` / `data` 状态生成 `.bin`，读取 layout DSL 的 `base` 作为加载地址，不依赖任何外部转换工具。本示例没有已初始化数据段，因此 `.bin` 应与最终 `code` 字节完全一致；该断言已包含在 `example\longan_nano\build-led.rkt` 中。

运行构建脚本后期望看到：

```text
bin=280 bytes, load=134217728
```

`load=134217728` 即 `0x08000000`。`.elf` 用于 GDB/objdump；DFU 只使用 `.bin`。
