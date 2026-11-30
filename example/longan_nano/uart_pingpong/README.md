# uart_pingpong (Longan Nano / GD32VF103CBT6)

裸机 USART0 输入验证示例：启动后打印提示，随后读取串口输入；收到 `ping` 回复 `pong`，其它输入回复 `unknown input`。用于验证开发板的 RX（PA10）输入能力。

## 目标与行为

- 芯片：GD32VF103CBT6（RV32IMAC）
- Flash：`0x08000000`，128KB
- SRAM：`0x20000000`，32KB；栈顶 `0x20008000`
- USART0：`TX = PA9`，`RX = PA10`
- 串口参数：`115200-8-N-1`
- 启动流程：
  1. 设置栈指针并写 SRAM marker `0x52563332` 到 `0x20000000`
  2. 使能 AFIO、GPIOA、USART0 时钟
  3. 配置 PA9 为复用推挽输出、PA10 为浮空输入
  4. 设置波特率并使能发送器、接收器和 UE
  5. 输出：

     ```text
     Please input 'ping'.\r\n
     ```

  6. 进入输入循环：
     - 收满 4 个字符即判定：恰好为 `ping` → `pong\r\n`，否则 → `unknown input\r\n`
     - 不必按 Enter；串口工具直接发送 `ping` 即可看到回复
     - 若输入不足 4 个字符，可按 Enter（CR 或 LF）提前结束：非空 → `unknown input\r\n`，空行忽略
     - 完全匹配区分大小写，且必须是正好 4 个字符

实现上使用 `s0` 记录当前输入已收字符数、`s1` 记录是否仍可能匹配 `ping`，逐字符比较，不依赖数据缓冲区。字符串常量由 `puts` 宏展开为逐字节 `uart_putc` 调用，因此本示例没有已初始化数据段。

## 硬件连接

Longan Nano 板载 USB-C 用于 DFU，不是本示例使用的 USART0。请使用独立 USB-TTL 转换器：

| USB-TTL | Longan Nano |
|---|---|
| GND | GND |
| RX | PA9（USART0_TX） |
| TX | PA10（USART0_RX） |

## 寄存器配置（假设复位后 PCLK2 = 8MHz）

| 寄存器 | 地址 | 写入/操作 |
|---|---:|---|
| RCU_APB2EN | `0x40021018` | OR `0x4005`（AFEN + PAEN + USART0EN） |
| GPIOA_CTL1 | `0x40010804` | 清 bits[11:4]，写入 `0x4A0`（PA9 AF PP 2MHz，PA10 floating input） |
| USART_BAUD | `0x40013808` | `0x45`（INTDIV=4，FRADIV=5） |
| USART_CTL0 | `0x4001380C` | `0x200C`（TEN bit3 + REN bit2 + UEN bit13） |
| USART_STAT | `0x40013800` | TX 轮询 TBE（bit7），RX 轮询 RBNE（bit5） |
| USART_DATA | `0x40013804` | TX 写字节，RX 用 `lbu` 读字节 |

> 时钟说明：本示例没有调用 `SystemInit`，按复位后的内部 8MHz 时钟计算 BAUD。若其它启动代码把 PCLK2 切到 108MHz，BAUD 需按 `USARTDIV = PCLK2 / (16 * 115200)` 重新计算，否则终端会看到乱码。

## 文件

- `kernel.scm` - ping/pong 状态机与 USART0 TX/RX 函数
- `rules-2.scm` - `li` / `puts` 宏与 `:putc-forms` 辅助函数
- `build.scm` - 构建清单，使用 layout DSL
- `rules-*.scm` - 示例本地规则链
- `build/` - 各阶段 dump

## 构建

在仓库根目录使用 Racket 7.5：

```powershell
& racket example\longan_nano\build-pingpong.rkt
```

构建脚本会按脚本位置定位仓库根目录，不依赖绝对路径。

产物：

- `uart_pingpong.o`
- `uart_pingpong.elf`（entry/load = `0x08000000`）
- `uart_pingpong.bin`（DFU 用）

## 烧录与观察

```powershell
dfu-util -a 0 -s 0x08000000:leave -D example/longan_nano/uart_pingpong/uart_pingpong.bin
```

打开串口终端，设置 `115200-8-N-1`，复位开发板。串口工具不需要勾选“加回车换行”，直接发送 `ping` 即可：

```text
Please input 'ping'.
ping
pong
hello
unknown input
ping
pong
```

说明：

- `ping` 的第 4 个字符到达后立即回复 `pong`，不等 Enter
- `hello` 收满 4 个字符后回复一次 `unknown input`
- 输入不足 4 个字符时，可按 Enter（CR 或 LF）提前结束；空行被忽略

> 只把 `.bin` 传给 `dfu-util -D`；`.elf` 用于 GDB/objdump。

## 校验

`wrap-bin` 直接从 TYPE 构建环境的 `code` / `data` 状态生成 `.bin`，读取 layout DSL 的 `base` 作为加载地址，不依赖任何外部转换工具。本示例没有已初始化数据段，因此 `.bin` 应与最终 `code` 字节完全一致；该断言已包含在 `example\longan_nano\build-pingpong.rkt` 中。

另外，构建 dump 中的 78 处 `call` / `jump` / `branch` 相对偏移已与编码后的 281 条 RV32 指令逐条核对，全部一致。

运行构建脚本后期望看到：

```text
bin=1124 bytes, load=134217728
```

`load=134217728` 即 `0x08000000`。
