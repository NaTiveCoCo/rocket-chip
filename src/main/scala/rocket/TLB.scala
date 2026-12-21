// See LICENSE.SiFive for license details.
// See LICENSE.Berkeley for license details.

package freechips.rocketchip.rocket

import chisel3._
import chisel3.util._
import chisel3.experimental.SourceInfo

import org.chipsalliance.cde.config._

import freechips.rocketchip.devices.debug.DebugModuleKey
import freechips.rocketchip.diplomacy.RegionType
import freechips.rocketchip.subsystem.CacheBlockBytes
import freechips.rocketchip.tile.{CoreModule, CoreBundle}
import freechips.rocketchip.tilelink._
import freechips.rocketchip.util.{OptimizationBarrier, SetAssocLRU, PseudoLRU, PopCountAtLeast, property}

import freechips.rocketchip.util.BooleanToAugmentedBoolean
import freechips.rocketchip.util.IntToAugmentedInt
import freechips.rocketchip.util.UIntToAugmentedUInt
import freechips.rocketchip.util.UIntIsOneOf
import freechips.rocketchip.util.SeqToAugmentedSeq
import freechips.rocketchip.util.SeqBoolBitwiseOps

case object ASIdBits extends Field[Int](0)
case object VMIdBits extends Field[Int](0)

/** =SFENCE=
  * rs1 rs2
  * {{{
  *  0   0 -> flush All
  *  0   1 -> flush by ASID
  *  1   1 -> flush by ADDR
  *  1   0 -> flush by ADDR and ASID
  * }}}
  * {{{
  * If rs1=x0 and rs2=x0, the fence orders all reads and writes made to any level of the page tables, for all address spaces.
  * If rs1=x0 and rs2!=x0, the fence orders all reads and writes made to any level of the page tables, but only for the address space identified by integer register rs2. Accesses to global mappings (see Section 4.3.1) are not ordered.
  * If rs1!=x0 and rs2=x0, the fence orders only reads and writes made to the leaf page table entry corresponding to the virtual address in rs1, for all address spaces.
  * If rs1!=x0 and rs2!=x0, the fence orders only reads and writes made to the leaf page table entry corresponding to the virtual address in rs1, for the address space identified by integer register rs2. Accesses to global mappings are not ordered.
  * }}}
  */
class SFenceReq(implicit p: Parameters) extends CoreBundle()(p) {
  val rs1 = Bool()
  val rs2 = Bool()
  val addr = UInt(vaddrBits.W)
  val asid = UInt((asIdBits max 1).W) // TODO zero-width
  val hv = Bool()
  val hg = Bool()
}

class TLBReq(lgMaxSize: Int)(implicit p: Parameters) extends CoreBundle()(p) {
  /** request address from CPU. */
  val vaddr = UInt(vaddrBitsExtended.W)
  /** don't lookup TLB, bypass vaddr as paddr */
  val passthrough = Bool()
  /** granularity */
  val size = UInt(log2Ceil(lgMaxSize + 1).W)
  /** memory command. */
  val cmd  = Bits(M_SZ.W)
  val prv = UInt(PRV.SZ.W)
  /** virtualization mode */
  val v = Bool()

}

class TLBExceptions extends Bundle {
  val ld = Bool()
  val st = Bool()
  val inst = Bool()
}

class TLBResp(lgMaxSize: Int = 3)(implicit p: Parameters) extends CoreBundle()(p) {
  // lookup responses
  val miss = Bool()
  /** physical address */
  val paddr = UInt(paddrBits.W)
  val gpa = UInt(vaddrBitsExtended.W)
  val gpa_is_pte = Bool()
  /** page fault exception */
  val pf = new TLBExceptions
  /** guest page fault exception */
  val gf = new TLBExceptions
  /** access exception */
  val ae = new TLBExceptions
  /** misaligned access exception */
  val ma = new TLBExceptions
  /** if this address is cacheable */
  val cacheable = Bool()
  /** if caches must allocate this address */
  val must_alloc = Bool()
  /** if this address is prefetchable for caches*/
  val prefetchable = Bool()
  /** size/cmd of request that generated this response*/
  val size = UInt(log2Ceil(lgMaxSize + 1).W)
  val cmd = UInt(M_SZ.W)

}

class TLBEntryData(implicit p: Parameters) extends CoreBundle()(p) {
  val ppn = UInt(ppnBits.W)
  /** pte.u user */
  val u = Bool()
  /** pte.g global */
  val g = Bool()
  /** access exception.
    * D$ -> PTW -> TLB AE
    * Alignment failed.
    */
  val ae_ptw = Bool()
  val ae_final = Bool()
  val ae_stage2 = Bool()
  /** page fault */
  val pf = Bool()
  /** guest page fault */
  val gf = Bool()
  /** supervisor write */
  val sw = Bool()
  /** supervisor execute */
  val sx = Bool()
  /** supervisor read */
  val sr = Bool()
  /** hypervisor write */
  val hw = Bool()
  /** hypervisor excute */
  val hx = Bool()
  /** hypervisor read */
  val hr = Bool()
  /** prot_w */
  val pw = Bool()
  /** prot_x */
  val px = Bool()
  /** prot_r */
  val pr = Bool()

  /** PutPartial */
  val ppp = Bool()
  /** AMO logical */
  val pal = Bool()
  /** AMO arithmetic */
  val paa = Bool()
  /** get/put effects */
  val eff = Bool()
  /** cacheable */
  val c = Bool()
  val inNACCAgentRegion = coreParams.hasNACC.option(Bool())
  val naccBitmapTag = coreParams.hasAnyNACCBitmap.option(UInt(coreParams.naccBitmapTagWidth.W))
  /** fragmented_superpage support */
  val fragmented_superpage = Bool()
}

/** basic cell for TLB data */
class TLBEntry(val nSectors: Int, val superpage: Boolean, val superpageOnly: Boolean)(implicit p: Parameters) extends CoreBundle()(p) {
  require(nSectors == 1 || !superpage)
  require(!superpageOnly || superpage)

  val level = UInt(log2Ceil(pgLevels).W)
  /** use vpn as tag */
  val tag_vpn = UInt(vpnBits.W)
  /** tag in vitualization mode */
  val tag_v = Bool()
  val naccA = coreParams.hasAnyNACCBitmap.option(Bool())
  def matchesA(a: Bool): Bool = naccA.map(_ === a).getOrElse(true.B)
  /** entry data */
  val data = Vec(nSectors, UInt(new TLBEntryData().getWidth.W))
  /** valid bit */
  val valid = Vec(nSectors, Bool())
  /** returns all entry data in this entry */
  def entry_data = data.map(_.asTypeOf(new TLBEntryData))
  /** returns the index of sector */
  private def sectorIdx(vpn: UInt) = vpn.extract(nSectors.log2-1, 0)
  /** returns the entry data matched with this vpn*/
  def getData(vpn: UInt) = OptimizationBarrier(data(sectorIdx(vpn)).asTypeOf(new TLBEntryData))
  /** returns whether a sector hits */
  def sectorHit(vpn: UInt, virtual: Bool) = valid.orR && sectorTagMatch(vpn, virtual)
  /** returns whether tag matches vpn */
  def sectorTagMatch(vpn: UInt, virtual: Bool) = (((tag_vpn ^ vpn) >> nSectors.log2) === 0.U) && (tag_v === virtual)
  /** returns hit signal */
  def hit(vpn: UInt, virtual: Bool): Bool = {
    if (superpage && usingVM) {
      var tagMatch = valid.head && (tag_v === virtual)
      for (j <- 0 until pgLevels) {
        val base = (pgLevels - 1 - j) * pgLevelBits
        val n = pgLevelBits + (if (j == 0) hypervisorExtraAddrBits else 0)
        val ignore = level < j.U || (superpageOnly && j == pgLevels - 1).B
        tagMatch = tagMatch && (ignore || (tag_vpn ^ vpn)(base + n - 1, base) === 0.U)
      }
      tagMatch
    } else {
      val idx = sectorIdx(vpn)
      valid(idx) && sectorTagMatch(vpn, virtual)
    }
  }
  /** returns the ppn of the input TLBEntryData */
  def ppn(vpn: UInt, data: TLBEntryData) = {
    val supervisorVPNBits = pgLevels * pgLevelBits
    if (superpage && usingVM) {
      var res = data.ppn >> pgLevelBits*(pgLevels - 1)
      for (j <- 1 until pgLevels) {
        val ignore = level < j.U || (superpageOnly && j == pgLevels - 1).B
        res = Cat(res, (Mux(ignore, vpn, 0.U) | data.ppn)(supervisorVPNBits - j*pgLevelBits - 1, supervisorVPNBits - (j + 1)*pgLevelBits))
      }
      res
    } else {
      data.ppn
    }
  }
  /** does the refill
    *
    * find the target entry with vpn tag
    * and replace the target entry with the input entry data
    */
  def insert(vpn: UInt, virtual: Bool, level: UInt, entry: TLBEntryData, a: Bool = {
    require(!coreParams.hasNACC, "NACC refill callers must supply captured A provenance")
    false.B
  }): Unit = {
    this.tag_vpn := vpn
    this.tag_v := virtual
    naccA.foreach(_ := a)
    this.level := level.extract(log2Ceil(pgLevels - superpageOnly.toInt)-1, 0)

    val idx = sectorIdx(vpn)
    valid(idx) := true.B
    data(idx) := entry.asUInt
  }

  def invalidate(): Unit = { valid.foreach(_ := false.B) }
  def invalidate(virtual: Bool): Unit = {
    for ((v, e) <- valid zip entry_data)
      when (tag_v === virtual) { v := false.B }
  }
  def invalidateVPN(vpn: UInt, virtual: Bool): Unit = {
    if (superpage) {
      when (hit(vpn, virtual)) { invalidate() }
    } else {
      when (sectorTagMatch(vpn, virtual)) {
        for (((v, e), i) <- (valid zip entry_data).zipWithIndex)
          when (tag_v === virtual && i.U === sectorIdx(vpn)) { v := false.B }
      }
    }
    // For fragmented superpage mappings, we assume the worst (largest)
    // case, and zap entries whose most-significant VPNs match
    when (((tag_vpn ^ vpn) >> (pgLevelBits * (pgLevels - 1))) === 0.U) {
      for ((v, e) <- valid zip entry_data)
        when (tag_v === virtual && e.fragmented_superpage) { v := false.B }
    }
  }
  def invalidateNonGlobal(virtual: Bool): Unit = {
    for ((v, e) <- valid zip entry_data)
      when (tag_v === virtual && !e.g) { v := false.B }
  }
}

/** TLB config
  *
  * @param nSets the number of sets of PTE, follow [[ICacheParams.nSets]]
  * @param nWays the total number of wayss of PTE, follow [[ICacheParams.nWays]]
  * @param nSectors the number of ways in a single PTE TLBEntry
  * @param nSuperpageEntries the number of SuperpageEntries
  */
case class TLBConfig(
    nSets: Int,
    nWays: Int,
    nSectors: Int = 4,
    nSuperpageEntries: Int = 4)

/** =Overview=
  * [[TLB]] is a TLB template which contains PMA logic and PMP checker.
  *
  * TLB caches PTE and accelerates the address translation process.
  * When tlb miss happens, ask PTW(L2TLB) for Page Table Walk.
  * Perform PMP and PMA check during the translation and throw exception if there were any.
  *
  *  ==Cache Structure==
  *  - Sectored Entry (PTE)
  *   - set-associative or direct-mapped
  *    - nsets = [[TLBConfig.nSets]]
  *    - nways = [[TLBConfig.nWays]] / [[TLBConfig.nSectors]]
  *    - PTEEntry( sectors = [[TLBConfig.nSectors]] )
  *   - LRU(if set-associative)
  *
  *  - Superpage Entry(superpage PTE)
  *   - fully associative
  *    - nsets = [[TLBConfig.nSuperpageEntries]]
  *    - PTEEntry(sectors = 1)
  *   - PseudoLRU
  *
  *  - Special Entry(PTE across PMP)
  *   - nsets = 1
  *   - PTEEntry(sectors = 1)
  *
  * ==Address structure==
  * {{{
  * |vaddr                                                 |
  * |ppn/vpn                                   | pgIndex   |
  * |                                          |           |
  * |           |nSets             |nSector    |           |}}}
  *
  * ==State Machine==
  * {{{
  * s_ready: ready to accept request from CPU.
  * s_request: when L1TLB(this) miss, send request to PTW(L2TLB), .
  * s_wait: wait for PTW to refill L1TLB.
  * s_wait_invalidate: L1TLB is waiting for respond from PTW, but L1TLB will invalidate respond from PTW.}}}
  *
  * ==PMP==
  * pmp check
  *  - special_entry: always check
  *  - other entry: check on refill
  *
  * ==Note==
  * PMA consume diplomacy parameter generate physical memory address checking logic
  *
  * Boom use Rocket ITLB, and its own DTLB.
  *
  * Accelerators:{{{
  *   sha3: DTLB
  *   gemmini: DTLB
  *   hwacha: DTLB*2+ITLB}}}
  * @param instruction true for ITLB, false for DTLB
  * @param lgMaxSize @todo seems granularity
  * @param cfg [[TLBConfig]]
  * @param edge collect SoC metadata.
  */
class TLB(instruction: Boolean, lgMaxSize: Int, cfg: TLBConfig)(implicit edge: TLEdgeOut, p: Parameters) extends CoreModule()(p) {
  override def desiredName = if (instruction) "ITLB" else "DTLB"
  require(!coreParams.hasAnyNACCBitmap || !usingHypervisor, "NACC does not support hypervisor translation")
  val io = IO(new Bundle {
    /** request from Core */
    val req = Flipped(Decoupled(new TLBReq(lgMaxSize)))
    /** response to Core */
    val resp = Output(new TLBResp(lgMaxSize))
    /** SFence Input */
    val sfence = Flipped(Valid(new SFenceReq))
    /** IO to PTW */
    val ptw = new TLBPTWIO
    /** suppress a TLB refill, one cycle after a miss */
    val kill = Input(Bool())
    // Set only by the trusted cache arbiter, never inferred from passthrough.
    val naccPTW = (coreParams.hasAnyNACCBitmap && !instruction).option(Input(Bool()))
  })
  io.ptw.customCSRs := DontCare

  val pageGranularityPMPs = pmpGranularity >= (1 << pgIdxBits)
  val vpn = io.req.bits.vaddr(vaddrBits-1, pgIdxBits)
  /** index for sectored_Entry */
  val memIdx = vpn.extract(cfg.nSectors.log2 + cfg.nSets.log2 - 1, cfg.nSectors.log2)
  /** TLB Entry */
  val sectored_entries = Reg(Vec(cfg.nSets, Vec(cfg.nWays / cfg.nSectors, new TLBEntry(cfg.nSectors, false, false))))
  /** Superpage Entry */
  val superpage_entries = Reg(Vec(cfg.nSuperpageEntries, new TLBEntry(1, true, true)))
  /** Special Entry
    *
    * If PMP granularity is less than page size, thus need additional "special" entry manage PMP.
    */
  val special_entry = (!pageGranularityPMPs).option(Reg(new TLBEntry(1, true, false)))
  def ordinary_entries = sectored_entries(memIdx) ++ superpage_entries
  def all_entries = ordinary_entries ++ special_entry
  def all_real_entries = sectored_entries.flatten ++ superpage_entries ++ special_entry

  val s_ready :: s_request :: s_wait :: s_wait_invalidate :: Nil = Enum(4)
  val state = RegInit(s_ready)
  // use vpn as refill_tag
  val r_refill_tag = Reg(UInt(vpnBits.W))
  val r_refill_a = coreParams.hasAnyNACCBitmap.option(Reg(Bool()))
  val r_superpage_repl_addr = Reg(UInt(log2Ceil(superpage_entries.size).W))
  val r_sectored_repl_addr = Reg(UInt(log2Ceil(sectored_entries.head.size).W))
  val r_sectored_hit = Reg(Valid(UInt(log2Ceil(sectored_entries.head.size).W)))
  val r_superpage_hit = Reg(Valid(UInt(log2Ceil(superpage_entries.size).W)))
  val r_vstage1_en = Reg(Bool())
  val r_stage2_en = Reg(Bool())
  val r_need_gpa = Reg(Bool())
  val r_gpa_valid = Reg(Bool())
  val r_gpa = Reg(UInt(vaddrBits.W))
  val r_gpa_vpn = Reg(UInt(vpnBits.W))
  val r_gpa_is_pte = Reg(Bool())
  val r_naccPendingRequestActualSU = coreParams.hasAnyNACCBitmap.option(Reg(Bool()))
  val r_naccBitmapOnly = coreParams.hasAnyNACCBitmap.option(RegInit(false.B))
  val r_naccBitmapPPN = coreParams.hasAnyNACCBitmap.option(Reg(UInt(ppnBits.W)))
  val r_naccRootValidationOnly = coreParams.hasNACC.option(RegInit(false.B))
  val r_naccBitmapResponseStale = coreParams.hasAnyNACCBitmap.option(RegInit(false.B))
  val naccBareTagValid = coreParams.hasAnyNACCBitmap.option(RegInit(false.B))
  val naccBareTagPPN = coreParams.hasAnyNACCBitmap.option(Reg(UInt(ppnBits.W)))
  val naccBareTag = coreParams.hasAnyNACCBitmap.option(Reg(UInt(coreParams.naccBitmapTagWidth.W)))

  /** privilege mode */
  val priv = io.req.bits.prv
  val priv_v = usingHypervisor.B && io.req.bits.v
  val priv_s = priv(0)
  // user mode and supervisor mode
  val priv_uses_vm = priv <= PRV.S.U
  val satp = Mux(priv_v, io.ptw.vsatp, io.ptw.ptbr)
  val stage1_en = usingVM.B && satp.mode(satp.mode.getWidth-1)
  /** VS-stage translation enable */
  val vstage1_en = usingHypervisor.B && priv_v && io.ptw.vsatp.mode(io.ptw.vsatp.mode.getWidth-1)
  /** G-stage translation enable */
  val stage2_en  = usingHypervisor.B && priv_v && io.ptw.hgatp.mode(io.ptw.hgatp.mode.getWidth-1)
  /** Enable Virtual Memory when:
    *  1. statically configured
    *  1. satp highest bits enabled
    *   i. RV32:
    *     - 0 -> Bare
    *     - 1 -> SV32
    *   i. RV64:
    *     - 0000 -> Bare
    *     - 1000 -> SV39
    *     - 1001 -> SV48
    *     - 1010 -> SV57
    *     - 1011 -> SV64
    *  1. In virtualization mode, vsatp highest bits enabled
    *  1. priv mode in U and S.
    *  1. in H & M mode, disable VM.
    *  1. no passthrough(micro-arch defined.)
    *
    * @see RV-priv spec 4.1.11 Supervisor Address Translation and Protection (satp) Register
    * @see RV-priv spec 8.2.18 Virtual Supervisor Address Translation and Protection Register (vsatp)
    */
  val vm_enabled = (stage1_en || stage2_en) && priv_uses_vm && !io.req.bits.passthrough
  val naccBitmapFatal = if (coreParams.hasAnyNACCBitmap) io.ptw.naccBitmapFatal.get else false.B
  val naccPTWAccess = io.naccPTW.getOrElse(false.B) && io.req.bits.passthrough
  if (coreParams.hasAnyNACCBitmap && !instruction) {
    when (io.req.valid && io.naccPTW.get) {
      assert(io.req.bits.passthrough, "PTW accesses must be physical")
    }
  }
  val naccActualSURequest = if (instruction)
    io.ptw.status.prv <= PRV.S.U && !io.req.bits.passthrough
  else
    io.req.bits.prv <= PRV.S.U && !naccPTWAccess
  val naccBitmapFatalApplies = naccBitmapFatal && naccActualSURequest

  /** 处于 A 世界（AS 或 AU）。
    *
    * hidden `A` 由 CSRFile 通过内部 bundle 传递，随世界切换由硬件维护，既不属于
    * `asstatus` 的软件可见值，也不能由软件读写。
    *
    * 全文件只有这一个「在不在 agent」的判据。早期的相位模型有两个互不等价的谓词——
    * 一个只看 state 字段，另一个还要求 CID 非零并区分 pendingReturn——它们可以给出
    * 相反答案（例如 state=Agent 且 pendingReturn=1 时）。`A` 把两者合成一个 bit，
    * 这一整类不一致随之消失；同时也不再需要「可信 M-mode 进出前手工置位/清位」
    * 那条外包给软件的不变量。
    */
  val naccAgentMode = if (coreParams.hasAnyNACCBitmap) {
    io.ptw.customCSRs.asStatusValue(
      if (instruction) NACCStatus.InternalCurrentA else NACCStatus.InternalDataA)
  } else false.B
  val naccRootPageAddress = satp.ppn << pgIdxBits
  val naccRootInBitmapTarget = if (coreParams.hasNACC) {
    inNACCBitmapTargetRange(naccRootPageAddress)
  } else {
    false.B
  }
  val naccRootTagKnown = if (coreParams.hasNACC) {
    !naccRootInBitmapTarget || io.ptw.naccRootTagValid.get
  } else {
    true.B
  }
  val naccRootTag = if (coreParams.hasNACC) {
    Mux(naccRootInBitmapTarget, io.ptw.naccRootTag.get, NACCBitmapTag.Normal.U)
  } else {
    NACCBitmapTag.Normal.U
  }
  /** top-root role gate：**只约束一个方向**——`A=1` 时根表必须是 `ROOT_L0` 页。
    *
    * 挡的是「Linux 把 `satp` 指向一张自己完全能写的普通页再进 A 世界」：那样 agent
    * 看到的每一条映射都由 Linux 决定。有了这条，Linux 只能在 monitor 认可过的那些
    * 根页表里选，选错只是调度错误。
    *
    * 反方向（`A=0` 时不许装 `ROOT_L0` 根表）**不成立，已删除**。世界切换不改 `satp`，
    * 两个世界共用同一张根页表，因此 `A=0` 带着容器 PGD 运行是**正常且必需**的状态：
    * Linux 要先在 `A=0` 时写 `satp` = 容器 PGD 才能 `SRET` 进去；`ECALL from AS` 退出
    * 后 `satp` 不变，Linux 的 trap handler 就跑在这张 PGD 上——内核半存在的全部理由
    * 正是这个。禁止它会让进入和退出两条路都在第一条指令上取指失败。
    *
    * 保护用户半的不是这条 gate，而是 `ROOT_L0` 的 sub-page 写权限：Linux 改不了
    * entry 0..255，也就无法重映射 agent 的地址空间。允许 `A=0` 走这张页表，它至多
    * 能沿着 agent 的下级页表走到 `PRIVATE_DATA` 页，而终端访问被 tag 拒绝。
    */
  val naccRootAllowed = if (coreParams.hasNACC) {
    !naccAgentMode ||
      (stage1_en && naccRootInBitmapTarget && naccRootTagKnown &&
        naccRootTag === NACCBitmapTag.RootL0.U)
  } else {
    true.B
  }
  // flush guest entries on vsatp.MODE Bare <-> SvXX transitions
  val v_entries_use_stage1 = RegInit(false.B)
  val vsatp_mode_mismatch  = priv_v && (vstage1_en =/= v_entries_use_stage1) && !io.req.bits.passthrough

  // share a single physical memory attribute checker (unshare if critical path)
  val refill_ppn = if (usingVM) io.ptw.resp.bits.pte.ppn(ppnBits-1, 0) else 0.U
  val naccBitmapOnlyResponse = if (coreParams.hasAnyNACCBitmap) {
    usingVM.B && io.ptw.resp.valid && io.ptw.resp.bits.naccBitmapOnly.get
  } else {
    false.B
  }
  val naccRootValidationOnlyResponse = if (coreParams.hasNACC) {
    naccBitmapOnlyResponse && io.ptw.resp.bits.naccRootValidationOnly.get
  } else {
    false.B
  }
  val ptwTranslationResponse = usingVM.B && io.ptw.resp.valid && !naccBitmapOnlyResponse
  /** sticky fatal后的late success只排空response，不得refill。 */
  val do_refill = ptwTranslationResponse && !naccBitmapFatal
  /** sfence invalidate refill */
  val invalidate_refill = state.isOneOf(s_request /* don't care */, s_wait_invalidate) || io.sfence.valid
  // PMP
  val mpu_ppn = Mux(do_refill, refill_ppn,
                Mux(vm_enabled && special_entry.nonEmpty.B, special_entry.map(e => e.ppn(vpn, e.getData(vpn))).getOrElse(0.U), io.req.bits.vaddr >> pgIdxBits))
  val mpu_physaddr = Cat(mpu_ppn, io.req.bits.vaddr(pgIdxBits-1, 0))
  def inNACCAgentRegion(addr: UInt): Bool = if (coreParams.hasNACC) {
    val physicalAddress = addr.padTo(xLen)
    physicalAddress >= io.ptw.customCSRs.naccSagentValue &&
      physicalAddress < io.ptw.customCSRs.naccEagentValue
  } else {
    false.B
  }
  def inNACCBitmapTargetRange(addr: UInt): Bool = if (coreParams.hasAnyNACCBitmap) {
    val physicalAddress = addr.padTo(xLen)
    physicalAddress >= io.ptw.customCSRs.naccBitmapTargetStartValue &&
      physicalAddress < io.ptw.customCSRs.naccBitmapTargetEndValue
  } else {
    false.B
  }
  /** final PA 是否与 packed bitmap backing memory 相交。
    * backing 大小由 target range 的 4 KiB 页数和每页 tag 宽度（2-bit 或 1-bit）唯一确定。
    */
  def overlapsNACCBitmapStorage(finalPPN: UInt): Bool = if (coreParams.hasAnyNACCBitmap) {
    val calcWidth = xLen + 1
    val targetStart = io.ptw.customCSRs.naccBitmapTargetStartValue.padTo(calcWidth)
    val targetEnd = io.ptw.customCSRs.naccBitmapTargetEndValue.padTo(calcWidth)
    val targetValid = targetEnd > targetStart &&
      !io.ptw.customCSRs.naccBitmapTargetStartValue(pgIdxBits - 1, 0).orR &&
      !io.ptw.customCSRs.naccBitmapTargetEndValue(pgIdxBits - 1, 0).orR
    val pageCount = (targetEnd - targetStart) >> pgIdxBits
    val bitmapBytes = if (coreParams.hasNACC1b) (pageCount + 7.U) >> 3 else (pageCount + 3.U) >> 2
    val storageStart = io.ptw.customCSRs.naccBitmapStorageBaseValue.padTo(calcWidth)
    val storageEnd = storageStart +& bitmapBytes
    val accessStart = Cat(finalPPN, io.req.bits.vaddr(pgIdxBits - 1, 0)).padTo(calcWidth + 1)
    val accessBytes = (1.U((calcWidth + 1).W) << io.req.bits.size)
    val accessEnd = accessStart +& accessBytes
    targetValid && storageEnd > storageStart &&
      accessStart < storageEnd.padTo(calcWidth + 2) && accessEnd > storageStart.padTo(calcWidth + 2)
  } else {
    false.B
  }
  val naccPrivilegeAllowed = priv === PRV.M.U || (priv === PRV.S.U && naccAgentMode)
  def naccBitmapTagAllowsRead(tag: UInt, finalPPN: UInt): Bool = {
    if (coreParams.hasNACC1b) {
      tag === 0.U || priv === PRV.M.U || naccAgentMode
    } else {
      MuxLookup(tag, false.B)(Seq(
        NACCBitmapTag.Normal.U -> true.B,
        NACCBitmapTag.RootL0.U -> (priv === PRV.M.U ||
          (naccAgentMode && priv === PRV.S.U) ||
          (stage1_en && finalPPN === satp.ppn)),
        NACCBitmapTag.PrivateData.U -> (priv === PRV.M.U || naccAgentMode),
        NACCBitmapTag.ImmutableRO.U -> true.B))
    }
  }
  def naccBitmapTagAllowsWrite(tag: UInt, finalPPN: UInt): Bool = {
    if (coreParams.hasNACC1b) {
      tag === 0.U || priv === PRV.M.U || naccAgentMode
    } else {
      val offsetWidth = pgIdxBits + 1
      val accessStart = io.req.bits.vaddr(pgIdxBits - 1, 0).padTo(offsetWidth)
      val accessBytes = (1.U(offsetWidth.W) << io.req.bits.size)(offsetWidth - 1, 0)
      val accessEnd = accessStart +& accessBytes
      val entirelyInKernelHalf = accessStart >= (BigInt(1) << (pgIdxBits - 1)).U &&
        accessEnd <= (BigInt(1) << pgIdxBits).U
      MuxLookup(tag, false.B)(Seq(
        NACCBitmapTag.Normal.U -> true.B,
        NACCBitmapTag.RootL0.U -> (priv === PRV.M.U ||
          (naccAgentMode && priv === PRV.S.U) ||
          (!naccAgentMode && priv === PRV.S.U && stage1_en &&
            finalPPN === satp.ppn && entirelyInKernelHalf)),
        NACCBitmapTag.PrivateData.U -> (priv === PRV.M.U || naccAgentMode),
        NACCBitmapTag.ImmutableRO.U -> (priv === PRV.M.U)))
    }
  }
  def naccBitmapTagAllowsExecute(tag: UInt): Bool = {
    if (coreParams.hasNACC1b) {
      tag === 0.U || priv === PRV.M.U || naccAgentMode
    } else {
      MuxLookup(tag, false.B)(Seq(
        NACCBitmapTag.Normal.U -> true.B,
        NACCBitmapTag.RootL0.U -> (priv === PRV.M.U),
        NACCBitmapTag.PrivateData.U -> (priv === PRV.M.U || naccAgentMode),
        NACCBitmapTag.ImmutableRO.U -> true.B))
    }
  }
  // Bare最终physical PFN与TLBResp.paddr使用同一截断宽度，不能携带virtual高位。
  val naccBarePPN = mpu_ppn(ppnBits-1, 0)
  val naccBarePageAddress = naccBarePPN << pgIdxBits
  val naccBareBitmapLookupRequired = if (coreParams.hasAnyNACCBitmap) {
    val cpuPhysical = if (instruction) !stage1_en && !io.req.bits.passthrough
      else !vm_enabled && !naccPTWAccess
    priv_uses_vm && cpuPhysical &&
      inNACCBitmapTargetRange(naccBarePageAddress) && !inNACCAgentRegion(naccBarePageAddress)
  } else {
    false.B
  }
  val naccBareTagHit = if (coreParams.hasAnyNACCBitmap) {
    naccBareTagValid.get && naccBareTagPPN.get === naccBarePPN
  } else {
    false.B
  }
  val naccBareTagExecuteAllowed = if (coreParams.hasAnyNACCBitmap && instruction) {
    naccBareTagHit && naccBitmapTagAllowsExecute(naccBareTag.get)
  } else {
    true.B
  }
  val naccBareBitmapMiss = naccBareBitmapLookupRequired && !naccBareTagHit && !naccBitmapFatalApplies
  val mpu_priv = if (coreParams.hasAnyNACCBitmap) {
    // Refill permission仍按S-effective检查；physical passthrough使用request自带的effective privilege。
    Mux[UInt](usingVM.B && do_refill, PRV.S.U, Cat(io.ptw.status.debug, priv))
  } else {
    Mux[UInt](usingVM.B && (do_refill || io.req.bits.passthrough /* PTW */), PRV.S.U, Cat(io.ptw.status.debug, priv))
  }
  val pmp = Module(new PMPChecker(lgMaxSize))
  pmp.io.addr := mpu_physaddr
  pmp.io.size := io.req.bits.size
  pmp.io.pmp := (io.ptw.pmp: Seq[PMP])
  pmp.io.prv := mpu_priv

  val pma = Module(new PMAChecker(edge.manager)(p))
  pma.io.paddr := mpu_physaddr
  // todo: using DataScratchpad doesn't support cacheable.
  val cacheable = pma.io.resp.cacheable && (instruction || !usingDataScratchpad).B
  val homogeneous = TLBPageLookup(edge.manager.managers, xLen, p(CacheBlockBytes), BigInt(1) << pgIdxBits, 1 << lgMaxSize)(mpu_physaddr).homogeneous
  // In M mode, if access DM address(debug module program buffer)
  val deny_access_to_debug = mpu_priv <= PRV.M.U && p(DebugModuleKey).map(dmp => dmp.address.contains(mpu_physaddr)).getOrElse(false.B)
  val prot_r = pma.io.resp.r && !deny_access_to_debug && pmp.io.r
  val prot_w = pma.io.resp.w && !deny_access_to_debug && pmp.io.w
  val prot_pp = pma.io.resp.pp
  val prot_al = pma.io.resp.al
  val prot_aa = pma.io.resp.aa
  val prot_x = pma.io.resp.x && !deny_access_to_debug && pmp.io.x
  val prot_eff = pma.io.resp.eff

  // hit check
  val sector_hits = sectored_entries(memIdx).map(e => e.matchesA(naccAgentMode) && e.sectorHit(vpn, priv_v))
  val superpage_hits = superpage_entries.map(e => e.matchesA(naccAgentMode) && e.hit(vpn, priv_v))
  val hitsVec = all_entries.map(e => vm_enabled && e.matchesA(naccAgentMode) && e.hit(vpn, priv_v))
  val real_hits = hitsVec.asUInt
  val hits = Cat(!vm_enabled, real_hits)

  // use ptw response to refill
  // permission bit arrays
  when (do_refill) {
    val pte = io.ptw.resp.bits.pte
    val refill_v = r_vstage1_en || r_stage2_en
    val newEntry = Wire(new TLBEntryData)
    newEntry.ppn := pte.ppn
    newEntry.c := cacheable
    newEntry.u := pte.u
    newEntry.g := pte.g && pte.v
    newEntry.ae_ptw := io.ptw.resp.bits.ae_ptw
    newEntry.ae_final := io.ptw.resp.bits.ae_final
    newEntry.ae_stage2 := io.ptw.resp.bits.ae_final && io.ptw.resp.bits.gpa_is_pte && r_stage2_en
    newEntry.pf := io.ptw.resp.bits.pf
    newEntry.gf := io.ptw.resp.bits.gf
    newEntry.hr := io.ptw.resp.bits.hr
    newEntry.hw := io.ptw.resp.bits.hw
    newEntry.hx := io.ptw.resp.bits.hx
    newEntry.sr := pte.sr()
    newEntry.sw := pte.sw()
    newEntry.sx := pte.sx()
    newEntry.pr := prot_r
    newEntry.pw := prot_w
    newEntry.px := prot_x
    newEntry.ppp := prot_pp
    newEntry.pal := prot_al
    newEntry.paa := prot_aa
    newEntry.eff := prot_eff
    newEntry.inNACCAgentRegion.foreach(_ := inNACCAgentRegion(refill_ppn << pgIdxBits))
    newEntry.naccBitmapTag.foreach(_ := io.ptw.resp.bits.naccBitmapTag.get)
    newEntry.fragmented_superpage := io.ptw.resp.bits.fragmented_superpage
    // refill special_entry
    when (special_entry.nonEmpty.B && !io.ptw.resp.bits.homogeneous) {
      special_entry.foreach { e =>
        e.insert(r_refill_tag, refill_v, io.ptw.resp.bits.level, newEntry, r_refill_a.getOrElse(false.B))
        if (coreParams.hasAnyNACCBitmap) {
          when (invalidate_refill) { e.invalidate() }
        }
      }
    }.elsewhen (io.ptw.resp.bits.level < (pgLevels-1).U) {
      val waddr = Mux(r_superpage_hit.valid && usingHypervisor.B, r_superpage_hit.bits, r_superpage_repl_addr)
      for ((e, i) <- superpage_entries.zipWithIndex) when (r_superpage_repl_addr === i.U) {
        e.insert(r_refill_tag, refill_v, io.ptw.resp.bits.level, newEntry, r_refill_a.getOrElse(false.B))
        when (invalidate_refill) { e.invalidate() }
      }
    // refill sectored_hit
    }.otherwise {
      val r_memIdx = r_refill_tag.extract(cfg.nSectors.log2 + cfg.nSets.log2 - 1, cfg.nSectors.log2)
      val waddr = Mux(r_sectored_hit.valid, r_sectored_hit.bits, r_sectored_repl_addr)
      for ((e, i) <- sectored_entries(r_memIdx).zipWithIndex) when (waddr === i.U) {
        when (!r_sectored_hit.valid) { e.invalidate() }
        e.insert(r_refill_tag, refill_v, 0.U, newEntry, r_refill_a.getOrElse(false.B))
        when (invalidate_refill) { e.invalidate() }
      }
    }

    r_gpa_valid := io.ptw.resp.bits.gpa.valid
    r_gpa := io.ptw.resp.bits.gpa.bits
    r_gpa_is_pte := io.ptw.resp.bits.gpa_is_pte
  }

  // get all entries data.
  val entries = all_entries.map(_.getData(vpn))
  val normal_entries = entries.take(ordinary_entries.size)
  // parallel query PPN from [[all_entries]], if VM not enabled return VPN instead
  val ppn = Mux1H(hitsVec :+ !vm_enabled, (all_entries zip entries).map{ case (entry, data) => entry.ppn(vpn, data) } :+ vpn(ppnBits-1, 0))

  val nPhysicalEntries = 1 + special_entry.size
  // generally PTW misaligned load exception.
  val ptw_ae_array = Cat(false.B, entries.map(_.ae_ptw).asUInt)
  val final_ae_array = Cat(false.B, entries.map(_.ae_final).asUInt)
  val ptw_pf_array = Cat(false.B, entries.map(_.pf).asUInt)
  val ptw_gf_array = Cat(false.B, entries.map(_.gf).asUInt)
  val sum = Mux(priv_v, io.ptw.gstatus.sum, io.ptw.status.sum)
  // if in hypervisor/machine mode, cannot read/write user entries.
  // if in superviosr/user mode, "If the SUM bit in the sstatus register is set, supervisor mode software may also access pages with U=1.(from spec)"
  val priv_rw_ok = Mux(!priv_s || sum, entries.map(_.u).asUInt, 0.U) | Mux(priv_s, ~entries.map(_.u).asUInt, 0.U)
  // if in hypervisor/machine mode, other than user pages, all pages are executable.
  // if in superviosr/user mode, only user page can execute.
  val priv_x_ok = Mux(priv_s, ~entries.map(_.u).asUInt, entries.map(_.u).asUInt)
  val stage1_bypass = Fill(entries.size, usingHypervisor.B) & (Fill(entries.size, !stage1_en) | entries.map(_.ae_stage2).asUInt)
  val mxr = io.ptw.status.mxr | Mux(priv_v, io.ptw.gstatus.mxr, false.B)
  // "The vsstatus field MXR, which makes execute-only pages readable, only overrides VS-stage page protection.(from spec)"
  val r_array = Cat(true.B, (priv_rw_ok & (entries.map(_.sr).asUInt | Mux(mxr, entries.map(_.sx).asUInt, 0.U))) | stage1_bypass)
  val w_array = Cat(true.B, (priv_rw_ok & entries.map(_.sw).asUInt) | stage1_bypass)
  val x_array = Cat(true.B, (priv_x_ok & entries.map(_.sx).asUInt) | stage1_bypass)
  val stage2_bypass = Fill(entries.size, !stage2_en)
  val hr_array = Cat(true.B, entries.map(_.hr).asUInt | Mux(io.ptw.status.mxr, entries.map(_.hx).asUInt, 0.U) | stage2_bypass)
  val hw_array = Cat(true.B, entries.map(_.hw).asUInt | stage2_bypass)
  val hx_array = Cat(true.B, entries.map(_.hx).asUInt | stage2_bypass)
  val nacc_access_array = if (coreParams.hasNACC) {
    val bitmapStorageAccessAllowed = !instruction.B && naccPrivilegeAllowed
    // A PTW S-mode read is not an AS explicit access, even when the requester is AU.
    val ptwPhysicalAllowed = priv === PRV.M.U
    val physicalAccessAllowed =
      (!inNACCAgentRegion(mpu_physaddr) || Mux(naccPTWAccess, ptwPhysicalAllowed, naccPrivilegeAllowed)) &&
      (!overlapsNACCBitmapStorage(mpu_ppn) || Mux(naccPTWAccess, ptwPhysicalAllowed, bitmapStorageAccessAllowed))
    val entryAccessAllowed = (normal_entries zip ordinary_entries).map { case (entry, tlbEntry) =>
      (!entry.inNACCAgentRegion.get || naccPrivilegeAllowed) &&
        (!overlapsNACCBitmapStorage(tlbEntry.ppn(vpn, entry)) || bitmapStorageAccessAllowed)
    }
    Cat(Fill(nPhysicalEntries, physicalAccessAllowed), entryAccessAllowed.asUInt)
  } else if (coreParams.hasNACC1b) {
    val bitmapStorageAccessAllowed = !instruction.B && priv === PRV.M.U
    val physicalAccessAllowed = naccPTWAccess ||
      (!overlapsNACCBitmapStorage(mpu_ppn) || bitmapStorageAccessAllowed)
    val entryAccessAllowed = (normal_entries zip ordinary_entries).map { case (entry, tlbEntry) =>
      !overlapsNACCBitmapStorage(tlbEntry.ppn(vpn, entry)) || bitmapStorageAccessAllowed
    }
    Cat(Fill(nPhysicalEntries, physicalAccessAllowed), entryAccessAllowed.asUInt)
  } else {
    Fill(nPhysicalEntries + normal_entries.size, true.B)
  }
  val naccGrantSpanMatch = if (coreParams.hasNACC && !instruction) {
    require(vaddrBits == 39, "NACC I/O grants require Sv39")
    val cfg = io.ptw.customCSRs.asGrantConfigValue
    val base = io.ptw.customCSRs.asGrantBaseValue
    val end = io.ptw.customCSRs.asGrantEndValue
    val start = io.req.bits.vaddr(vaddrBits - 2, 0).padTo(64)
    val accessEnd = start +& (1.U(64.W) << io.req.bits.size)
    cfg(0) && base < end && end <= (BigInt(1) << 38).U(64.W) &&
      vm_enabled && !io.req.bits.passthrough && !badVA(false) &&
      priv === PRV.S.U && !naccAgentMode && io.ptw.status.sum &&
      stage1_en && satp.ppn === cfg(47, 4) && !io.req.bits.vaddr(vaddrBits - 1) &&
      start >= base && accessEnd <= end
  } else false.B
  val nacc_tag_read_array = if (coreParams.hasAnyNACCBitmap) {
    val physicalTagAllowed = !naccBareBitmapLookupRequired || !naccBareTagHit ||
      naccBitmapTagAllowsRead(naccBareTag.get, naccBarePPN)
    val entryAllowed = (entries zip all_entries).map { case (entry, tlbEntry) =>
      naccBitmapTagAllowsRead(entry.naccBitmapTag.get, tlbEntry.ppn(vpn, entry)) ||
        (coreParams.hasNACC.B && entry.naccBitmapTag.get === NACCBitmapTag.PrivateData.U && naccGrantSpanMatch &&
          io.ptw.customCSRs.asGrantConfigValue(1))
    }
    Cat(physicalTagAllowed, entryAllowed.asUInt)
  } else {
    Fill(nPhysicalEntries + normal_entries.size, true.B)
  }
  val nacc_tag_write_array = if (coreParams.hasAnyNACCBitmap) {
    val physicalTagAllowed = !naccBareBitmapLookupRequired || !naccBareTagHit ||
      naccBitmapTagAllowsWrite(naccBareTag.get, naccBarePPN)
    val entryAllowed = (entries zip all_entries).map { case (entry, tlbEntry) =>
      naccBitmapTagAllowsWrite(entry.naccBitmapTag.get, tlbEntry.ppn(vpn, entry)) ||
        (coreParams.hasNACC.B && entry.naccBitmapTag.get === NACCBitmapTag.PrivateData.U && naccGrantSpanMatch &&
          io.ptw.customCSRs.asGrantConfigValue(2))
    }
    Cat(physicalTagAllowed, entryAllowed.asUInt)
  } else {
    Fill(nPhysicalEntries + normal_entries.size, true.B)
  }
  val nacc_execute_array = if (coreParams.hasAnyNACCBitmap && instruction) {
    // bit ordering与hits一致：ordinary最低，optional special其上，Bare/physical最高。
    // A missing tag stalls through naccBareBitmapMiss; it is not an execute denial.
    val physicalExecuteAllowed = !naccBareBitmapLookupRequired || !naccBareTagHit || naccBareTagExecuteAllowed
    Cat(physicalExecuteAllowed, entries.map(e => naccBitmapTagAllowsExecute(e.naccBitmapTag.get)).asUInt)
  } else {
    Fill(nPhysicalEntries + normal_entries.size, true.B)
  }
  // These array is for each TLB entries.
  // user mode can read: PMA OK, TLB OK, AE OK
  val pr_array = Cat(Fill(nPhysicalEntries, prot_r), normal_entries.map(_.pr).asUInt) & ~(ptw_ae_array | final_ae_array) & nacc_access_array & nacc_tag_read_array
  // user mode can write: PMA OK, TLB OK, AE OK
  val pw_array = Cat(Fill(nPhysicalEntries, prot_w), normal_entries.map(_.pw).asUInt) & ~(ptw_ae_array | final_ae_array) & nacc_access_array & nacc_tag_write_array
  // user mode can write: PMA OK, TLB OK, AE OK
  val px_array = Cat(Fill(nPhysicalEntries, prot_x), normal_entries.map(_.px).asUInt) & ~(ptw_ae_array | final_ae_array) & nacc_access_array & nacc_execute_array
  // put effect
  val eff_array = Cat(Fill(nPhysicalEntries, prot_eff), normal_entries.map(_.eff).asUInt)
  // cacheable
  val c_array = Cat(Fill(nPhysicalEntries, cacheable), normal_entries.map(_.c).asUInt)
  // put partial
  val ppp_array = Cat(Fill(nPhysicalEntries, prot_pp), normal_entries.map(_.ppp).asUInt)
  // atomic arithmetic
  val paa_array = Cat(Fill(nPhysicalEntries, prot_aa), normal_entries.map(_.paa).asUInt)
  // atomic logic
  val pal_array = Cat(Fill(nPhysicalEntries, prot_al), normal_entries.map(_.pal).asUInt)
  val ppp_array_if_cached = ppp_array | c_array
  val paa_array_if_cached = paa_array | (if(usingAtomicsInCache) c_array else 0.U)
  val pal_array_if_cached = pal_array | (if(usingAtomicsInCache) c_array else 0.U)
  val prefetchable_array = Cat((cacheable && homogeneous) << (nPhysicalEntries-1), normal_entries.map(_.c).asUInt)

  // vaddr misaligned: vaddr[1:0]=b00
  val misaligned = (io.req.bits.vaddr & (UIntToOH(io.req.bits.size) - 1.U)).orR
  val naccDataMisaligned = (coreParams.hasAnyNACCBitmap && !instruction).B && misaligned
  def badVA(guestPA: Boolean): Bool = {
    val additionalPgLevels = (if (guestPA) io.ptw.hgatp else satp).additionalPgLevels
    val extraBits = if (guestPA) hypervisorExtraAddrBits else 0
    val signed = !guestPA
    val nPgLevelChoices = pgLevels - minPgLevels + 1
    val minVAddrBits = pgIdxBits + minPgLevels * pgLevelBits + extraBits
    (for (i <- 0 until nPgLevelChoices) yield {
      val mask = ((BigInt(1) << vaddrBitsExtended) - (BigInt(1) << (minVAddrBits + i * pgLevelBits - signed.toInt))).U
      val maskedVAddr = io.req.bits.vaddr & mask
      additionalPgLevels === i.U && !(maskedVAddr === 0.U || signed.B && maskedVAddr === mask)
    }).orR
  }
  val bad_gpa =
    if (!usingHypervisor) false.B
    else vm_enabled && !stage1_en && badVA(true)
  val bad_va =
    if (!usingVM || (minPgLevels == pgLevels && vaddrBits == vaddrBitsExtended)) false.B
    else vm_enabled && stage1_en && badVA(false)
  // root tag 只有 `A=1` 时才被 `naccRootAllowed` 消费，因此也只在那时才去取。
  // 否则 Linux 每次把 satp 切到 target range 内的普通 PGD 都要白做一次 bitmap load。
  val naccRootValidationMiss = coreParams.hasNACC.B && vm_enabled && !bad_va && naccAgentMode &&
    naccRootInBitmapTarget && !naccRootTagKnown && !naccBitmapFatalApplies
  /** AS may bootstrap in Bare; AU must have a protected paged root.
    * Keep this gate independent of vm_enabled, which is false in Bare.
    * Instruction requests use current privilege/world; data requests use the
    * effective privilege/world, including MPRV+MPP+MPA. Physical PTW requests
    * bypass this gate, while final-PA permissions and sticky fatal still apply.
    */
  val naccAUBareDenied = coreParams.hasNACC.B && naccAgentMode &&
    priv === PRV.U.U && !stage1_en &&
    (if (instruction) !io.req.bits.passthrough else !naccPTWAccess) && !naccBitmapFatalApplies
  /** root gate 的总拒绝信号。两个 disjunct 走同一条汇合路径：抑制同周期的
    * page fault 与 miss，改为产出 access fault。 */
  val naccRootDenied = (coreParams.hasNACC.B && vm_enabled && !bad_va &&
    !naccRootValidationMiss && !naccRootAllowed && !naccBitmapFatalApplies) ||
    naccAUBareDenied
  /** AU 只能使用Sv39用户半；AS仍可按普通权限访问Linux高半NORMAL映射。 */
  val naccAUHighHalfDenied = coreParams.hasNACC.B && naccAgentMode && priv === PRV.U.U &&
    io.req.bits.vaddr(vaddrBits - 1) && !io.req.bits.passthrough
  val naccAccessPolicyDenied = naccRootDenied || naccAUHighHalfDenied

  val cmd_lrsc = usingAtomics.B && io.req.bits.cmd.isOneOf(M_XLR, M_XSC)
  val cmd_amo_logical = usingAtomics.B && isAMOLogical(io.req.bits.cmd)
  val cmd_amo_arithmetic = usingAtomics.B && isAMOArithmetic(io.req.bits.cmd)
  val cmd_put_partial = io.req.bits.cmd === M_PWR
  val cmd_read = isRead(io.req.bits.cmd)
  val cmd_readx = usingHypervisor.B && io.req.bits.cmd === M_HLVX
  val cmd_write = isWrite(io.req.bits.cmd)
  val cmd_write_perms = cmd_write ||
    io.req.bits.cmd.isOneOf(M_FLUSH_ALL, M_WOK) // not a write, but needs write permissions
  val naccImmutableROArray = if (coreParams.hasNACC) {
    val physicalIsRO = naccBareBitmapLookupRequired && naccBareTagHit &&
      naccBareTag.get === NACCBitmapTag.ImmutableRO.U
    Cat(physicalIsRO, entries.map(e => e.naccBitmapTag.get === NACCBitmapTag.ImmutableRO.U).asUInt)
  } else {
    0.U((nPhysicalEntries + normal_entries.size).W)
  }
  val lrscAllowed = Mux((usingDataScratchpad || usingAtomicsOnlyForIO).B, 0.U, c_array)
  val ae_array =
    Mux(misaligned, eff_array, 0.U) |
    Mux(cmd_lrsc, ~lrscAllowed, 0.U)

  // access exception needs SoC information from PMA
  val ae_ld_array = Mux(cmd_read, ae_array | ~Mux(cmd_readx, pr_array & px_array, pr_array), 0.U)
  val ae_st_array =
    Mux(cmd_write_perms, ae_array | ~pw_array, 0.U) |
    Mux(cmd_put_partial, ~ppp_array_if_cached, 0.U) |
    Mux(cmd_amo_logical, ~pal_array_if_cached, 0.U) |
    Mux(cmd_amo_arithmetic, ~paa_array_if_cached, 0.U)
  val must_alloc_array =
    Mux(cmd_put_partial, ~ppp_array, 0.U) |
    Mux(cmd_amo_logical, ~pal_array, 0.U) |
    Mux(cmd_amo_arithmetic, ~paa_array, 0.U) |
    Mux(cmd_lrsc, ~0.U(pal_array.getWidth.W), 0.U)
  val pf_ld_array = Mux(cmd_read, ((~Mux(cmd_readx, x_array, r_array) & ~ptw_ae_array) | ptw_pf_array) & ~ptw_gf_array, 0.U)
  val pf_st_array = Mux(cmd_write_perms, ((~w_array & ~ptw_ae_array) | ptw_pf_array) & ~ptw_gf_array, 0.U)
  val pf_inst_array = ((~x_array & ~ptw_ae_array) | ptw_pf_array) & ~ptw_gf_array
  val naccTagReadDenied = coreParams.hasAnyNACCBitmap.B && !bad_va && cmd_read &&
    ((~nacc_tag_read_array) & hits).orR
  // For non-M writes to IMMUTABLE_RO, preserve the standard Store Page Fault
  // when PTE write/A/D checks fail (pf_st_array). Raise a Store/AMO Access Fault
  // once those checks pass or in Bare mode.
  val naccTagWriteDenied = coreParams.hasAnyNACCBitmap.B && !bad_va && cmd_write_perms &&
    ((~nacc_tag_write_array) & ~(naccImmutableROArray & pf_st_array) & hits).orR
  val naccExecutePolicyDenied = coreParams.hasAnyNACCBitmap.B && instruction.B && !bad_va && !bad_gpa &&
    ((~nacc_execute_array) & hits).orR
  val naccTagPolicyDenied = naccTagReadDenied || naccTagWriteDenied || naccExecutePolicyDenied
  val gf_ld_array = Mux(priv_v && cmd_read, (~Mux(cmd_readx, hx_array, hr_array) & ~ptw_ae_array) | ptw_gf_array, 0.U)
  val gf_st_array = Mux(priv_v && cmd_write_perms, (~hw_array & ~ptw_ae_array) | ptw_gf_array, 0.U)
  val gf_inst_array = Mux(priv_v, (~hx_array & ~ptw_ae_array) | ptw_gf_array, 0.U)

  val gpa_hits = {
    val need_gpa_mask = if (instruction) gf_inst_array else gf_ld_array | gf_st_array
    val hit_mask = Fill(ordinary_entries.size, r_gpa_valid && r_gpa_vpn === vpn) | Fill(all_entries.size, !vstage1_en)
    hit_mask | ~need_gpa_mask(all_entries.size-1, 0)
  }

  val tlb_hit_if_not_gpa_miss = real_hits.orR
  val tlb_hit = (real_hits & gpa_hits).orR
  // leads to s_request
  val tlb_miss = vm_enabled && !vsatp_mode_mismatch && !bad_va && !tlb_hit &&
    !naccBitmapFatalApplies && !naccRootValidationMiss && !naccAccessPolicyDenied

  val sectored_plru = new SetAssocLRU(cfg.nSets, sectored_entries.head.size, "plru")
  val superpage_plru = new PseudoLRU(superpage_entries.size)
  when (io.req.valid && vm_enabled) {
    // replace
    when (sector_hits.orR) { sectored_plru.access(memIdx, OHToUInt(sector_hits)) }
    when (superpage_hits.orR) { superpage_plru.access(OHToUInt(superpage_hits)) }
  }

  // Superpages create the possibility that two entries in the TLB may match.
  // This corresponds to a software bug, but we can't return complete garbage;
  // we must return either the old translation or the new translation.  This
  // isn't compatible with the Mux1H approach.  So, flush the TLB and report
  // a miss on duplicate entries.
  val multipleHits = PopCountAtLeast(real_hits, 2)

  // only pull up req.ready when this is s_ready state.
  io.req.ready := state === s_ready
  // page fault
  io.resp.pf.ld := !naccBitmapFatalApplies && !naccAccessPolicyDenied && !naccTagPolicyDenied && ((bad_va && cmd_read) || (pf_ld_array & hits).orR)
  io.resp.pf.st := !naccBitmapFatalApplies && !naccAccessPolicyDenied && !naccTagPolicyDenied && ((bad_va && cmd_write_perms) || (pf_st_array & hits).orR)
  io.resp.pf.inst := !naccBitmapFatalApplies && !naccAccessPolicyDenied && !naccTagPolicyDenied && (bad_va || (pf_inst_array & hits).orR)
  // guest page fault
  io.resp.gf.ld := !naccBitmapFatalApplies && !naccAccessPolicyDenied && !naccTagPolicyDenied && ((bad_gpa && cmd_read) || (gf_ld_array & hits).orR)
  io.resp.gf.st := !naccBitmapFatalApplies && !naccAccessPolicyDenied && !naccTagPolicyDenied && ((bad_gpa && cmd_write_perms) || (gf_st_array & hits).orR)
  io.resp.gf.inst := !naccBitmapFatalApplies && !naccAccessPolicyDenied && !naccTagPolicyDenied && (bad_gpa || (gf_inst_array & hits).orR)
  // access exception
  io.resp.ae.ld := Mux(naccBitmapFatalApplies || naccAccessPolicyDenied, cmd_read, (ae_ld_array & hits).orR)
  io.resp.ae.st := Mux(naccBitmapFatalApplies || naccAccessPolicyDenied, cmd_write_perms, (ae_st_array & hits).orR)
  io.resp.ae.inst := Mux(naccBitmapFatalApplies || naccAccessPolicyDenied || naccExecutePolicyDenied, instruction.B, (~px_array & hits).orR)
  // misaligned
  io.resp.ma.ld := !naccBitmapFatalApplies && !naccAccessPolicyDenied && !naccTagPolicyDenied && misaligned && cmd_read
  io.resp.ma.st := !naccBitmapFatalApplies && !naccAccessPolicyDenied && !naccTagPolicyDenied && misaligned && cmd_write
  io.resp.ma.inst := false.B // this is up to the pipeline to figure out
  io.resp.cacheable := (c_array & hits).orR
  io.resp.must_alloc := (must_alloc_array & hits).orR
  io.resp.prefetchable := (prefetchable_array & hits).orR && edge.manager.managers.forall(m => !m.supportsAcquireB || m.supportsHint).B
  io.resp.miss := Mux(naccBitmapFatalApplies || naccAccessPolicyDenied || naccTagPolicyDenied, false.B,
    ptwTranslationResponse || naccBitmapOnlyResponse || vsatp_mode_mismatch || tlb_miss ||
      naccBareBitmapMiss || naccRootValidationMiss || multipleHits)
  if (coreParams.hasAnyNACCBitmap && !instruction) {
    // The shared MPU is checking the refill address in this cycle. Retry the
    // current request before using its physical permission or Bare-tag result.
    when (do_refill || naccBitmapOnlyResponse) { io.resp.miss := true.B }
    // Trap misaligned data requests before translation or policy checks, while
    // preserving the existing sticky-fatal fail-stop priority.
    when (misaligned) {
      io.resp.pf.ld := false.B
      io.resp.pf.st := false.B
      io.resp.gf.ld := false.B
      io.resp.gf.st := false.B
      io.resp.ae.ld := naccBitmapFatalApplies && cmd_read
      io.resp.ae.st := naccBitmapFatalApplies && cmd_write_perms
      io.resp.ma.ld := !naccBitmapFatalApplies && cmd_read
      io.resp.ma.st := !naccBitmapFatalApplies && cmd_write
      io.resp.miss := false.B
    }
  }
  io.resp.paddr := Cat(ppn, io.req.bits.vaddr(pgIdxBits-1, 0))
  io.resp.size := io.req.bits.size
  io.resp.cmd := io.req.bits.cmd
  io.resp.gpa_is_pte := vstage1_en && r_gpa_is_pte
  io.resp.gpa := {
    val page = Mux(!vstage1_en, Cat(bad_gpa, vpn), r_gpa >> pgIdxBits)
    val offset = Mux(io.resp.gpa_is_pte, r_gpa(pgIdxBits-1, 0), io.req.bits.vaddr(pgIdxBits-1, 0))
    Cat(page, offset)
  }

  val naccPendingPTWBlocked = if (coreParams.hasAnyNACCBitmap) {
    naccBitmapFatal && r_naccPendingRequestActualSU.get && state === s_request
  } else {
    false.B
  }
  io.ptw.req.valid := state === s_request && !naccPendingPTWBlocked
  io.ptw.req.bits.valid := !io.kill
  io.ptw.req.bits.bits.addr := r_refill_tag
  io.ptw.req.bits.bits.naccA.foreach(_ := r_refill_a.get)
  io.ptw.req.bits.bits.vstage1 := r_vstage1_en
  io.ptw.req.bits.bits.stage2 := r_stage2_en
  io.ptw.req.bits.bits.need_gpa := r_need_gpa
  io.ptw.req.bits.bits.naccBitmapOnly.foreach(_ := r_naccBitmapOnly.getOrElse(false.B))
  io.ptw.req.bits.bits.naccBitmapPPN.foreach(_ := r_naccBitmapPPN.getOrElse(0.U))
  io.ptw.req.bits.bits.naccRootValidationOnly.foreach(_ := r_naccRootValidationOnly.getOrElse(false.B))

  if (usingVM) {
    when(io.ptw.req.fire && io.ptw.req.bits.valid) {
      r_gpa_valid := false.B
      r_gpa_vpn   := r_refill_tag
    }

    val sfence = io.sfence.valid
    if (coreParams.hasAnyNACCBitmap) {
      when (io.ptw.req.fire && io.ptw.req.bits.valid && r_naccBitmapOnly.get) {
        r_naccBitmapResponseStale.get := false.B
      }
      when ((sfence || io.kill) && state =/= s_ready && r_naccBitmapOnly.get) {
        r_naccBitmapResponseStale.get := true.B
      }
      when (sfence) {
        naccBareTagValid.get := false.B
      }
      when (naccBitmapOnlyResponse) {
        assert(r_naccBitmapOnly.get, "NACC bitmap-only response without a matching TLB request")
        when (!naccRootValidationOnlyResponse && state === s_wait &&
          !r_naccBitmapResponseStale.get && !sfence && !io.kill && !naccBitmapFatal) {
          naccBareTagValid.get := true.B
          naccBareTagPPN.get := r_naccBitmapPPN.get
          naccBareTag.get := io.ptw.resp.bits.naccBitmapTag.get
        }
      }
    }
    // this is [[s_ready]]
    // handle miss/hit at the first cycle.
    // if miss, request PTW(L2TLB).
    when (io.req.fire && !naccDataMisaligned && (tlb_miss || naccBareBitmapMiss || naccRootValidationMiss)) {
      state := s_request
      r_refill_tag := vpn
      r_refill_a.foreach(_ := naccAgentMode)
      val naccMetadataOnly = naccBareBitmapMiss || naccRootValidationMiss
      r_need_gpa := Mux(naccMetadataOnly, false.B, tlb_hit_if_not_gpa_miss)
      r_vstage1_en := Mux(naccMetadataOnly, false.B, vstage1_en)
      r_stage2_en := Mux(naccMetadataOnly, false.B, stage2_en)
      r_naccPendingRequestActualSU.foreach(_ := naccActualSURequest)
      r_naccBitmapOnly.foreach(_ := naccMetadataOnly)
      r_naccBitmapPPN.foreach(_ := Mux(naccRootValidationMiss, satp.ppn, naccBarePPN))
      r_naccRootValidationOnly.foreach(_ := naccRootValidationMiss)
      r_superpage_repl_addr := replacementEntry(superpage_entries, superpage_plru.way)
      r_sectored_repl_addr := replacementEntry(sectored_entries(memIdx), sectored_plru.way(memIdx))
      r_sectored_hit.valid := sector_hits.orR
      r_sectored_hit.bits := OHToUInt(sector_hits)
      r_superpage_hit.valid := superpage_hits.orR
      r_superpage_hit.bits := OHToUInt(superpage_hits)
    }
    // Handle SFENCE.VMA when send request to PTW.
    // SFENCE.VMA    io.ptw.req.ready     kill
    //       ?                 ?            1
    //       0                 0            0
    //       0                 1            0 -> s_wait
    //       1                 0            0 -> s_wait_invalidate
    //       1                 0            0 -> s_ready
    when (state === s_request) {
      // SFENCE.VMA will kill TLB entries based on rs1 and rs2. It will take 1 cycle.
      when (sfence) { state := s_ready }
      // here should be io.ptw.req.fire, but assert(io.ptw.req.ready === true.B)
      // fire -> s_wait
      when (io.ptw.req.ready) { state := Mux(sfence, s_wait_invalidate, s_wait) }
      // If CPU kills request(frontend.s2_redirect)
      when (io.kill) { state := s_ready }
      // 尚未被PTW接受的S/U request在观察到sticky fatal后直接撤回。
      when (naccPendingPTWBlocked) { state := s_ready }
    }
    // sfence in refill will results in invalidate
    when (state === s_wait && sfence) {
      state := s_wait_invalidate
    }
    // after CPU acquire response, go back to s_ready.
    when (io.ptw.resp.valid) {
      state := s_ready
    }

    // SFENCE processing logic.
    when (sfence) {
      assert(!io.sfence.bits.rs1 || (io.sfence.bits.addr >> pgIdxBits) === vpn)
      for (e <- all_real_entries) {
        val hv = usingHypervisor.B && io.sfence.bits.hv
        val hg = usingHypervisor.B && io.sfence.bits.hg
        when (!hg && io.sfence.bits.rs1) { e.invalidateVPN(vpn, hv) }
        .elsewhen (!hg && io.sfence.bits.rs2) { e.invalidateNonGlobal(hv) }
        .otherwise { e.invalidate(hv || hg) }
      }
    }
    when(io.req.fire && vsatp_mode_mismatch) {
      all_real_entries.foreach(_.invalidate(true.B))
      v_entries_use_stage1 := vstage1_en
    }
    when (multipleHits || reset.asBool) {
      all_real_entries.foreach(_.invalidate())
    }

    ccover(io.ptw.req.fire, "MISS", "TLB miss")
    ccover(io.ptw.req.valid && !io.ptw.req.ready, "PTW_STALL", "TLB miss, but PTW busy")
    ccover(state === s_wait_invalidate, "SFENCE_DURING_REFILL", "flush TLB during TLB refill")
    ccover(sfence && !io.sfence.bits.rs1 && !io.sfence.bits.rs2, "SFENCE_ALL", "flush TLB")
    ccover(sfence && !io.sfence.bits.rs1 && io.sfence.bits.rs2, "SFENCE_ASID", "flush TLB ASID")
    ccover(sfence && io.sfence.bits.rs1 && !io.sfence.bits.rs2, "SFENCE_LINE", "flush TLB line")
    ccover(sfence && io.sfence.bits.rs1 && io.sfence.bits.rs2, "SFENCE_LINE_ASID", "flush TLB line/ASID")
    ccover(multipleHits, "MULTIPLE_HITS", "Two matching translations in TLB")
  }

  def ccover(cond: Bool, label: String, desc: String)(implicit sourceInfo: SourceInfo) =
    property.cover(cond, s"${if (instruction) "I" else "D"}TLB_$label", "MemorySystem;;" + desc)
  /** Decides which entry to be replaced
    *
    * If there is a invalid entry, replace it with priorityencoder;
    * if not, replace the alt entry
    *
    * @return mask for TLBEntry replacement
    */
  def replacementEntry(set: Seq[TLBEntry], alt: UInt) = {
    val valids = set.map(_.valid.orR).asUInt
    Mux(valids.andR, alt, PriorityEncoder(~valids))
  }
}
