// See LICENSE.SiFive for license details.

package freechips.rocketchip.tile

import chisel3._

import org.chipsalliance.cde.config.Parameters

case class CustomCSR(id: Int, mask: BigInt, init: Option[BigInt])

object CustomCSR {
  def constant(id: Int, value: BigInt): CustomCSR = CustomCSR(id, BigInt(0), Some(value))
}

class CustomCSRIO(implicit p: Parameters) extends CoreBundle {
  val ren = Output(Bool())          // set by CSRFile, indicates an instruction is reading the CSR
  val wen = Output(Bool())          // set by CSRFile, indicates an instruction is writing the CSR
  val wdata = Output(UInt(xLen.W))  // wdata provided by instruction writing CSR
  val value = Output(UInt(xLen.W))  // current value of CSR in CSRFile

  val stall = Input(Bool())         // reads and writes to this CSR should stall (must be bounded)

  val set = Input(Bool())           // set/sdata enables external agents to set the value of this CSR
  val sdata = Input(UInt(xLen.W))
}

class CustomCSRs(implicit p: Parameters) extends CoreBundle {
  // Not all cores have these CSRs, but those that do should follow the same
  // numbering conventions.  So we list them here but default them to None.
  protected def bpmCSRId = 0x7c0
  protected def bpmCSR: Option[CustomCSR] = None

  protected def chickenCSRId = 0x7c1
  protected def chickenCSR: Option[CustomCSR] = None

  // If you override this, you'll want to concatenate super.decls
  def decls: Seq[CustomCSR] = bpmCSR.toSeq ++ chickenCSR

  val csrs = Vec(decls.size, new CustomCSRIO)

  def flushBTB = getOrElse(bpmCSR, _.wen, false.B)
  def bpmStatic = getOrElse(bpmCSR, _.value(0), false.B)
  def disableDCacheClockGate = getOrElse(chickenCSR, _.value(0), false.B)
  def disableICacheClockGate = getOrElse(chickenCSR, _.value(1), false.B)
  def disableCoreClockGate = getOrElse(chickenCSR, _.value(2), false.B)
  def disableSpeculativeICacheRefill = getOrElse(chickenCSR, _.value(3), false.B)
  def suppressCorruptOnGrantData = getOrElse(chickenCSR, _.value(9), false.B)
  // NACC A-mode。软件读取 `asstatus` 时看不到 hidden `A`；CSRFile 只在这条
  // 内部 bundle 上附加 current/effective world，供 TLB/PTW 做权限判定。
  def asStatusValue = 0.U(xLen.W)
  def asEpcValue = 0.U(xLen.W)
  def naccSagentValue = 0.U(xLen.W)
  def naccEagentValue = 0.U(xLen.W)
  def naccBitmapStorageBaseValue = 0.U(xLen.W)
  def naccBitmapTargetStartValue = 0.U(xLen.W)
  def naccBitmapTargetEndValue = 0.U(xLen.W)
  def naccBitmapSummaryCSR = decls.indexWhere(_.id == freechips.rocketchip.rocket.NACCCSRs.bitmapSummary)
  def naccBitmapSummaryWrite = getByIdOrElse(freechips.rocketchip.rocket.NACCCSRs.bitmapSummary, _.wen, false.B)
  def naccBitmapSummaryCommand = getByIdOrElse(freechips.rocketchip.rocket.NACCCSRs.bitmapSummary, _.wdata, 0.U(xLen.W))
  def naccBitmapLayoutWrite = (0x7d0 to 0x7d4).map(id => getByIdOrElse(id, _.wen, false.B)).reduce(_ || _)
  def asGrantBaseValue = 0.U(xLen.W)
  def asGrantEndValue = 0.U(xLen.W)
  def asGrantConfigValue = 0.U(xLen.W)

  protected def getByIdOrElse[T](id: Int, f: CustomCSRIO => T, alt: T): T = {
    val idx = decls.indexWhere(_.id == id)
    if (idx < 0) alt else f(csrs(idx))
  }

  protected def getOrElse[T](csr: Option[CustomCSR], f: CustomCSRIO => T, alt: T): T =
    csr.map(c => getByIdOrElse(c.id, f, alt)).getOrElse(alt)
}

// Rocket NACC CSR storage and accessors. BOOM retains its existing declarations.
class NACCCustomCSRs(implicit p: Parameters) extends CustomCSRs {
  import freechips.rocketchip.rocket.{NACCCSRs, NACCStatus}

  private def naccDecls: Seq[CustomCSR] = if (coreParams.hasNACC) {
    require(xLen == 64, "NACC requires RV64")
    val full = (BigInt(1) << xLen) - 1
    val page = full & ~BigInt(4095)
    Seq(CustomCSR(NACCCSRs.asstatus, NACCStatus.StoredMask, Some(BigInt(0)))) ++
      Seq(NACCCSRs.astvec, NACCCSRs.asepc, NACCCSRs.ascause, NACCCSRs.astval,
        NACCCSRs.asscratch, NACCCSRs.asip, NACCCSRs.asie, NACCCSRs.aedeleg,
        NACCCSRs.aideleg).map(CustomCSR(_, full, Some(BigInt(0)))) ++
      Seq(NACCCSRs.sagent, NACCCSRs.eagent, NACCCSRs.bitmapStorageBase,
        NACCCSRs.bitmapTargetStart, NACCCSRs.bitmapTargetEnd).map(CustomCSR(_, page, Some(BigInt(0)))) ++
      Seq(CustomCSR(NACCCSRs.asgrantbase, full, Some(BigInt(0))),
        CustomCSR(NACCCSRs.asgrantend, full, Some(BigInt(0))),
        CustomCSR(NACCCSRs.asgrantcfg, NACCCSRs.grantConfigMask, Some(BigInt(0))),
        CustomCSR(NACCCSRs.bitmapSummary, BigInt(0), Some(BigInt(0))))
  } else Nil

  override def decls = super.decls ++ naccDecls
  override def asStatusValue = getByIdOrElse(NACCCSRs.asstatus, _.value, 0.U(xLen.W))
  override def asEpcValue = getByIdOrElse(NACCCSRs.asepc, _.value, 0.U(xLen.W))
  override def naccSagentValue = getByIdOrElse(NACCCSRs.sagent, _.value, 0.U(xLen.W))
  override def naccEagentValue = getByIdOrElse(NACCCSRs.eagent, _.value, 0.U(xLen.W))
  override def naccBitmapStorageBaseValue = getByIdOrElse(NACCCSRs.bitmapStorageBase, _.value, 0.U(xLen.W))
  override def naccBitmapTargetStartValue = getByIdOrElse(NACCCSRs.bitmapTargetStart, _.value, 0.U(xLen.W))
  override def naccBitmapTargetEndValue = getByIdOrElse(NACCCSRs.bitmapTargetEnd, _.value, 0.U(xLen.W))
  override def asGrantBaseValue = getByIdOrElse(NACCCSRs.asgrantbase, _.value, 0.U(xLen.W))
  override def asGrantEndValue = getByIdOrElse(NACCCSRs.asgrantend, _.value, 0.U(xLen.W))
  override def asGrantConfigValue = getByIdOrElse(NACCCSRs.asgrantcfg, _.value, 0.U(xLen.W))
}
