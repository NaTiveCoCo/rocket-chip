# NACRE Modifications to Rocket Chip (`rocket-chip`)

本仓库基于上游 **Rocket Chip**（基线提交 `55bcad0f5`）扩展，实现 **NACRE** 架构的共享处理器核心微架构机制（CSR、特权级状态机、PTW、ITLB/TLB 与 Rocket-NACRE 完整 RTL）。BOOM v3 核直接复用本仓库的 `CSRFile`、`PTW` 与前端 `TLB`，因此本仓库构成 NACRE 硬件 **TCB** 的核心底座。

主集成仓库与唯一硬件权威规范见：[NaTiveCoCo/nacc_boom](https://github.com/NaTiveCoCo/nacc_boom)（硬件规范：`specs/hardware/a-mode-privilege-model/hw_design.md`；全栈改造索引：`docs/modifications.md`）。

---

## 1. 定位与改动概览

- **上游基线**：Rocket Chip（`55bcad0f5`）
- **改动规模**：共 **16 个文件**（`+1,457 / -92` 原始行），其中新增 `src/main/scala/rocket/NACC.scala`（`+137` 行），核心改造集中在 `PTW.scala`、`TLB.scala` 与 `CSR.scala`。
- **核心硬件特性**：
  1. **AS/AU 特权域与 hidden `A` 状态位**（`NACC.scala`、`CSR.scala`）：新增对软件不可读写的 hidden `A` 世界选择位（`AS = (A=1, priv=S)`，`AU = (A=1, priv=U)`）；通过 `asstatus`（`0x7c2`）按模式施加读写掩码管理 `MPA`/`SPA`/`ASPA`/`ASPP`/`ASPIE`/`ASIE`；提供独立 `ASRET` 指令、`AS_ECALL`（cause `24`）、`SRET(SPA=1)` 强制经由 `astvec` 进入可信入口，以及 `MPRV=1` 下按 `MPP+MPA` 生效的显式访存语义。
  2. **4 KiB 2-bit 物理页位图与 2 MiB Summary 加速**（`PTW.scala`、`TLB.scala`）：维护 4 态 PFN 标签（`Normal=0`、`RootL0=1`、`PrivateData=2`、`ImmutableRO=3`，后者为硬件强制全局禁写、支持共享读/执行的只读镜像页）与 `bitmapSummary`（`0x7d5`）快速过滤；支持 `ROOT_L0` 半表写保护（Linux `S` 仅可写内核半 Sv39 顶层项 `256..511`）及 2 MiB / 1 GiB 大页重叠 target 时的 4 KiB 碎片页表处理。
  3. **`A`-Provenance TLB 隔离与 Raw-Tag 缓存**（`TLB.scala`、`PTW.scala`）：TLB 表项缓存原始 2-bit raw tag 并标记 `A` provenance，命中时按实时状态重算权限，在世界切换进入 `AS` 时无需冗余 `SFENCE.VMA`。
  4. **字节级单向 `I/O Grant Window`**（`NACC.scala`、`CSR.scala`、`TLB.scala`）：新增 AS/M 独占 CSR `asgrantbase`（`0x5c7`）、`asgrantend`（`0x5c8`）、`asgrantcfg`（`0x5c9`），支持 `S` 域单次 syscall 期间零拷贝直达指定字节范围，并在 `SRET` 返回 `AS` 时由硬件自动清空。
  5. **CS-PTW 页表角色校验**（`PTW.scala`、`TLB.scala`）：硬件 PTW 在多级页表走查时校验每一级页表页的物理页位图角色（根页表仅接受 `Normal`/`RootL0`，下级页表仅接受 `Normal`，拒绝 `PrivateData`），并将受保护区旁路严格限定为 `priv=M`。
  6. **完整 Rocket-NACRE RTL 与可选 1-bit `M-Bitmap` 配置**（`Configs.scala`、`PTW.scala`、`CSR.scala`、`TLB.scala`）：提供 `WithNACC` 与 `WithRocketPMPs(16)` 匹配配置，并通过参数 `useNACC1b` 在同一代码树上支持 1-bit 硬件位图对照基线（`M-Bitmap`）。

---

## 2. 自定义 CSR 与异常编码速查（`NACC.scala`）

| 编码 | 名称 | 访问权限 | 作用 |
|---|---|---|---|
| `0x7c2` | `asstatus` | M / S / AS（按字段掩码） | `MPA`(0)、`SPA`(1)、`ASPA`(2)、`ASPP`(3)、`ASPIE`(4)、`ASIE`(5) |
| `0x5c0..0x5c6` | `astvec`, `asepc`, `ascause`, `astval`, `asscratch`, `asip`, `asie` | 仅 AS / M | A 世界独立 trap CSR |
| `0x5c7..0x5c9` | `asgrantbase`, `asgrantend`, `asgrantcfg` | 仅 AS / M | 字节级单向 `I/O Grant Window` 配置 |
| `0x7c3..0x7c4` | `aedeleg`, `aideleg` | 仅 M | A 世界异常与中断委派掩码 |
| `0x7d0..0x7d5` | `sagent`, `eagent`, `bitmapStorageBase`, `bitmapTargetStart`, `bitmapTargetEnd`, `bitmapSummary` | 仅 M | Agent 保护区间、位图基址/范围与 2 MiB summary |
| cause `24` | `AS_ECALL` | — | 仅 `AS` 执行 `ECALL` 触发，与普通 `S_ECALL` 区分 |

---

## 3. 修改文件清单（16 个）

| 文件 | 变更 | 说明 |
|---|---|---|
| `src/main/scala/rocket/NACC.scala` | 新增 `+137` 行 | CSR 地址、位域掩码、`AS_ECALL` 与 2-bit PFN bitmap 编码常量 |
| `src/main/scala/rocket/PTW.scala` | `+593` / `-` | 2-bit/1-bit 位图查表、2 MiB summary、4 KiB 大页碎片与 CS-PTW 角色校验 |
| `src/main/scala/rocket/TLB.scala` | `+432` / `-` | `A`-provenance 隔离、raw-tag 实时判权、Bare 访存控制、Grant 校验与 M-only 旁路 |
| `src/main/scala/rocket/CSR.scala` | `+264` / `-` | hidden `A`、`asstatus`、`ASRET`/`SRET(SPA=1)`、Grant CSR 自动清零与 `useNACC1b` |
| `src/main/scala/tile/CustomCSRs.scala` | `+49` 行 | Custom CSR 扩展定义 |
| `src/main/scala/rocket/{RocketCore,DCache,HellaCache,IDecode,Instructions,Configs,DebugROB}.scala`、`tile/{Core,RocketTile,LazyRoCC}.scala`、`vsrc/debug_rob.v` | 轻量连线 | `ASRET` 译码、有效特权/世界信号传递、`WithNACC`/`WithRocketPMPs` 配置片段 |

---

## 4. 查看完整 Diff 与分支说明

```bash
# 查看相对上游 Rocket Chip 的完整改动统计
git diff --stat 55bcad0f5..HEAD
```

- **`NACRE-porting`**（主开发分支）与 **`m-bitmap-1b`**：二者在硬件仓库中指向同一提交（`useNACC` 与 `useNACC1b` 为同一套 Chisel 代码的编译期配置开关）。
- **冻结 Tag**：`paper-submission-20261209`（含 CS-PTW 防护）、`pre-csptw-u280-baseline-20261206`（CS-PTW 合入前基线）。
