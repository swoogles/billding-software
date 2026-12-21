package crestedbutte

private object PlanId:
  import scala.scalajs.js
  import scala.scalajs.js.annotation.JSGlobal

  // Use browser's crypto.randomUUID() which is available in modern browsers
  @js.native
  @JSGlobal("crypto")
  private object Crypto extends js.Object:
    def randomUUID(): String = js.native

  def generate(): String = Crypto.randomUUID()
