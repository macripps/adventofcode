package aoc

import io.opentelemetry.api.common.{AttributeKey, Attributes}
import io.opentelemetry.instrumentation.logback.appender.v1_0.OpenTelemetryAppender
import io.opentelemetry.instrumentation.runtimetelemetry.RuntimeTelemetry
import io.opentelemetry.sdk.OpenTelemetrySdk
import io.opentelemetry.sdk.autoconfigure.AutoConfiguredOpenTelemetrySdk
import io.opentelemetry.sdk.resources.Resource

import java.util.concurrent.TimeUnit
import scala.jdk.CollectionConverters._

/**
 * OpenTelemetry setup shared by the runners.
 *
 * Traces, metrics and logs are exported over OTLP to http://localhost:4318,
 * where the collector from docker-compose.yaml forwards them to Tempo,
 * Prometheus and Loki. Anything can be overridden with the standard OTEL_*
 * environment variables, e.g. OTEL_SDK_DISABLED=true to turn it all off, or
 * OTEL_EXPORTER_OTLP_ENDPOINT to send somewhere else.
 */
final class Telemetry private (val sdk: OpenTelemetrySdk, runtime: RuntimeTelemetry) {

  /** Flushes everything still buffered (the runners are short-lived) and stops exporting. */
  def shutdown(): Unit = {
    // SDK first: its final export reads the JVM gauges, which need the runtime collector open.
    sdk.shutdown().join(10, TimeUnit.SECONDS)
    runtime.close()
  }
}

object Telemetry {
  // Resource attributes: set once per process, so they label every span, metric and log.
  val Year: AttributeKey[String] = AttributeKey.stringKey("aoc.year")
  val Day: AttributeKey[String] = AttributeKey.stringKey("aoc.day")

  // Span and metric attributes.
  val Part: AttributeKey[java.lang.Long] = AttributeKey.longKey("aoc.part")
  val Phase: AttributeKey[String] = AttributeKey.stringKey("aoc.phase")
  val Outcome: AttributeKey[String] = AttributeKey.stringKey("aoc.outcome")
  val Answer: AttributeKey[String] = AttributeKey.stringKey("aoc.answer")
  val Expected: AttributeKey[String] = AttributeKey.stringKey("aoc.test.expected")
  val Actual: AttributeKey[String] = AttributeKey.stringKey("aoc.test.actual")

  private val ServiceInstanceId: AttributeKey[String] = AttributeKey.stringKey("service.instance.id")

  private val Defaults = Map(
    "otel.service.name" -> "adventofcode",
    // Export metrics often enough to see JVM memory and CPU during a long run.
    "otel.metric.export.interval" -> "5000",
    // The collector is local: if it isn't running, give up at once rather than
    // retrying with backoff and holding up the end of every run.
    "otel.java.exporter.otlp.retry.disabled" -> "true",
  )

  /** Builds the SDK, registers it as the global OpenTelemetry, and starts log and JVM capture. */
  def init(resourceAttributes: Attributes): Telemetry = {
    val sdk = AutoConfiguredOpenTelemetrySdk.builder()
      .addPropertiesSupplier(() => Defaults.asJava)
      .addResourceCustomizer((resource, _) =>
        resource.merge(Resource.create(resourceAttributes.toBuilder
          // Each run would otherwise get a random id, which Prometheus turns into an
          // `instance` label: one series per run, so "latest value" queries break.
          .put(ServiceInstanceId, "local")
          .build())))
      .setResultAsGlobal()
      .build()
      .getOpenTelemetrySdk

    OpenTelemetryAppender.install(sdk)
    new Telemetry(sdk, RuntimeTelemetry.create(sdk))
  }
}
