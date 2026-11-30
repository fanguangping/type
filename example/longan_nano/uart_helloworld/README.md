# uart_helloworld (Longan Nano / GD32VF103CBT6)

裸机 USART0 最小驱动冒烟示例，直接在 `main` 中轮询发送字符串。

## 目标与行为

- 芯片：GD32VF103CBT6（RV32IMAC）
- Flash：`0x08000000`，128KB
- SRAM：`0x20000000`，32KB；栈顶 `0x20008000`
- USART0：`TX = PA9`，`RX = PA10`
- 串口参数：`115200-8-N-1`
- 启动后：
  1. 设置栈指针并写 SRAM marker `0x52563332` 到 `0x20000000`
  2. 使能 AFIO、GPIOA、USART0 时钟
  3. 配置 PA9 为复用推挽输出、PA10 为浮空输入
  4. 设置波特率并使能发送器/UE
  5. 轮询 `USART_STAT.TBE` 并逐字节发送：

     ```text
     Hello, Longan Nano UART!\r\n
     ```

  6. 发送完成后自旋

## 硬件连接

Longan Nano 板载 USB-C 用于 DFU，不是本示例使用的 USART0。请使用独立 USB-TTL 转换器：

| USB-TTL | Longan Nano |
|---|---|
| GND | GND |
| RX | PA9（USART0_TX） |

PA10（USART0_RX）已配置为浮空输入，但本示例只发送，不接收。

## 寄存器配置（假设复位后 PCLK2 = 8MHz）

| 寄存器 | 地址 | 写入/操作 |
|---|---:|---|
| RCU_APB2EN | `0x40021018` | OR `0x4005`（AFEN + PAEN + USART0EN） |
| GPIOA_CTL1 | `0x40010804` | 清 bits[11:4]，写入 `0x4A0`（PA9 AF PP 2MHz，PA10 floating input） |
| USART_BAUD | `0x40013808` | `0x45`（INTDIV=4，FRADIV=5） |
| USART_CTL0 | `0x4001380C` | `0x2008`（TEN bit3 + UEN bit13，8 数据位，无校验） |
| USART_STAT | `0x40013800` | 轮询 TBE（bit7） |
| USART_DATA | `0x40013804` | 写入待发送字节 |

> 时钟说明：本示例没有调用 `SystemInit`，按复位后的内部 8MHz 时钟计算 BAUD。Longan Nano 若经其他启动代码切到 108MHz，则 BAUD 需按 `USARTDIV = PCLK2 / (16 * 115200)` 重新计算（108MHz 时约 `0x3AA`），否则终端会看到乱码。

## 构建

在仓库根目录使用 Racket 7.5：

```powershell
& racket example\longan_nano\build-uart.rkt
```

构建脚本会按脚本位置定位仓库根目录，不依赖绝对路径。

产物：

- `uart_helloworld.o`
- `uart_helloworld.elf`（entry/load = `0x08000000`）
- `uart_helloworld.bin`（DFU 用）

## 烧录与观察

```powershell
dfu-util -a 0 -s 0x08000000:leave -D example/longan_nano/uart_helloworld/uart_helloworld.bin
```

打开串口终端，设置 `115200-8-N-1`，复位开发板，应看到：

```text
Hello, Longan Nano UART!
```

> 只把 `.bin` 传给 `dfu-util -D`；`.elf` 用于 GDB/objdump。

## 校验

`wrap-bin` 直接从 TYPE 构建环境的 `code` / `data` 状态生成 `.bin`，读取 layout DSL 的 `base` 作为加载地址，不依赖任何外部转换工具。本示例没有已初始化数据段，因此 `.bin` 应与最终 `code` 字节完全一致；该断言已包含在 `example\longan_nano\build-uart.rkt` 中。

运行构建脚本后期望看到：

```text
bin=536 bytes, load=134217728
```

`load=134217728` 即 `0x08000000`。ELF 的入口与 LOAD 地址同样由 layout DSL 指定为 `0x08000000`。
