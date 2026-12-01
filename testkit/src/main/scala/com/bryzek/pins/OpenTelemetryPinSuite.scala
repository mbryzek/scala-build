package com.bryzek.pins

import io.opentelemetry.api.OpenTelemetry
import io.opentelemetry.context.Context
import org.scalatest.matchers.must.Matchers
import org.scalatest.wordspec.AnyWordSpec

/** The OpenTelemetry API pair this build resolves is pinned by `BryzekPins.opentelemetry` rather
  * than inherited from selenium, which pins 1.28.0, and every way that pin can be wrong resolves
  * cleanly and says nothing.
  *
  * Both advisories the pin exists for are resource exhaustion in a header parser: quadratic time on
  * a long W3C `tracestate` (GHSA-ccrj-gw8r-854m, fixed in 1.67.0) and unbounded allocation on a
  * large `baggage` (GHSA-rcgg-9c38-7xpx, fixed in 1.62.0). Observing either as behaviour means a
  * timing or a heap measurement, which is a flaky test rather than a refusal, so this reads the
  * resolved versions instead, which is the whole of what the pin controls: remove it and whatever
  * the classpath brings transitively is what resolves.
  *
  * The pair is asserted too. The API's OSGi manifest imports `io.opentelemetry.context` at its own
  * minor and above, so an override naming the API alone resolves cleanly and leaves the context
  * artifact on selenium's version.
  *
  * ==Running it==
  * Published in `scala-build-testkit`, every dependency `Provided`, so what it exercises is the
  * consuming build's own resolution. A build runs it by declaring it in its own tests:
  *
  * {{
  * package com.bryzek.pins
  *
  * class OpenTelemetryPinSpec extends OpenTelemetryPinSuite
  * }}
  */
abstract class OpenTelemetryPinSuite extends AnyWordSpec with Matchers {

  /** The release that fixed the quadratic `tracestate` parse (GHSA-ccrj-gw8r-854m), the later of the
    * two advisories' fixes. This is the advisory's floor rather than the pin's, so moving the pin
    * does not touch it.
    */
  private val Floor = (1, 67, 0)

  private val VersionPattern = """^(\d+)\.(\d+)\.(\d+).*$""".r

  private def resolved(artifact: String, cls: Class[?]): (Int, Int, Int) = {
    val reported = Option(cls.getPackage.getImplementationVersion).getOrElse(
      fail(s"the $artifact jar declares no Implementation-Version, so the pin cannot be checked")
    )
    reported match {
      case VersionPattern(major, minor, patch) => (major.toInt, minor.toInt, patch.toInt)
      case other => fail(s"$artifact reported an unparseable version: $other")
    }
  }

  private val ordering = scala.math.Ordering[(Int, Int, Int)]

  "the resolved OpenTelemetry API" must {

    "resolve opentelemetry-api at or above the release that fixed both header parsers" in {
      val api = resolved("opentelemetry-api", classOf[OpenTelemetry])
      withClue(
        s"resolved opentelemetry-api ${api.productIterator.mkString(".")}, which GHSA-ccrj-gw8r-854m affects: "
      ) {
        ordering.gteq(api, Floor) mustBe true
      }
    }

    "resolve opentelemetry-context at the same version as the API" in {
      resolved("opentelemetry-context", classOf[Context]) mustBe resolved("opentelemetry-api", classOf[OpenTelemetry])
    }
  }
}
