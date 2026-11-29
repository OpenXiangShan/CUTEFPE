package cute

import chisel3._
import org.chipsalliance.cde.config._

trait CuteFpeParameters {
  def cuteFpeConfig: CuteFpeConfig

  def ReduceWidth: Int
  def ResultWidth: Int
  def MinGroupSize: Int
  def MinDataTypeWidth: Int
  def ScaleElementWidth: Int
}

object DefaultCuteFpeParameters extends CuteFpeParameters {
  def cuteFpeConfig: CuteFpeConfig = CuteFpeConfig()

  def ReduceWidth: Int = 512
  def ResultWidth: Int = 32
  def MinGroupSize: Int = 16
  def MinDataTypeWidth: Int = 4
  def ScaleElementWidth: Int = 8
}

case object CuteFpeParamsKey extends Field[CuteFpeParameters](DefaultCuteFpeParameters)

trait HasCuteFpeParameters extends CuteFpeParameters {
  implicit val p: Parameters

  private def fpeParams: CuteFpeParameters = p(CuteFpeParamsKey)

  def cuteFpeConfig: CuteFpeConfig = fpeParams.cuteFpeConfig

  def ReduceWidth: Int = fpeParams.ReduceWidth
  def ResultWidth: Int = fpeParams.ResultWidth
  def MinGroupSize: Int = fpeParams.MinGroupSize
  def MinDataTypeWidth: Int = fpeParams.MinDataTypeWidth
  def ScaleElementWidth: Int = fpeParams.ScaleElementWidth
}

class CuteFpeModule(implicit val p: Parameters) extends Module with HasCuteFpeParameters
class CuteFpeBundle(implicit val p: Parameters) extends Bundle with HasCuteFpeParameters
