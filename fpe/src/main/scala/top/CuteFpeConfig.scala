package cute

case class CuteFpeConfig(
  enableTf32Fp32: Boolean = false,
  enableFp16Fp32: Boolean = false,
  enableMxfp4Fp32: Boolean = false,
  enableMxfp8Fp32: Boolean = false,
  enableNvfp4Fp32: Boolean = false,
  enableInt8Int32: Boolean = true
) {
  def enableFp4withsf: Boolean = enableNvfp4Fp32 || enableMxfp4Fp32

  def enableScalingFactor: Boolean = enableFp4withsf || enableMxfp8Fp32
}
