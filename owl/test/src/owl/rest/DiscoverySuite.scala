// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import java.util.concurrent.{CountDownLatch, TimeUnit}

import scala.concurrent.duration.FiniteDuration

import owl.app.{FeatureMsg, JobContext}
import owl.net.{Ipv4, ProbeResult}
import owl.rest.DiscoveryMsg.*
import owl.rest.openapi.{ApiSpec, OpenApiParser, SpecLoader, SpecVersion}
import owl.testkit.{FakeHttpClient, FakeProber, FakeTrafficSource, Fixtures, SyncJobs}
import owl.testkit.FakeHttpClient.{ok, response}

class DiscoverySuite extends munit.FunSuite:
  private val yamlSpec = Fixtures.read("openapi/petstore-3.0.yaml")
  private val jsonSpec = Fixtures.read("openapi/petstore-2.0.json")
  private val petstore = "Swagger Petstore 1.0.7"

  private def tcp(listening: (String, Int)*) = FakeTrafficSource.tcp(listening*)

  private def run(
      target: Target,
      http: FakeHttpClient,
      prober: FakeProber = FakeProber(Map.empty),
      traffic: FakeTrafficSource = tcp(),
      lookup: Discovery.Lookup = h => Left(s"unexpected lookup of $h")
  ): List[FeatureMsg] =
    SyncJobs.run(Discovery.JobKey, Discovery.discoverJob(target, http, prober, traffic, lookup))

  private def specs(msgs: List[FeatureMsg]): List[DiscoveredSpec] = msgs.collect { case SpecFound(s) => s }

  private def progress(msgs: List[FeatureMsg]): List[(Int, Int)] =
    msgs.collect { case DiscoveryProgress(done, total) => (done, total) }

  test("candidate ports: the listening ones on localhost, the default list elsewhere, an explicit port always"):
    val listening = Vector(22, 8080)
    for h <- Vector("localhost", "127.0.0.1", "::1") do
      assertEquals(Discovery.candidatePorts(Target.Host(h, None), listening), listening, h)
    val remote = Discovery.candidatePorts(Target.Host("10.0.0.5", None), listening)
    assertEquals(remote, Vector(80, 443, 3000, 5000) ++ (8000 to 8090))
    assertEquals((remote.size, remote.last), (95, 8090))
    assertEquals(Discovery.candidatePorts(Target.Host("10.0.0.5", Some(9000)), listening), Vector(9000))
    assertEquals(Discovery.candidatePorts(Target.Host("localhost", Some(9000)), listening), Vector(9000))
    assertEquals(Discovery.candidatePorts(Target.SpecUrl("https://h/spec.json"), listening), Vector(443))

  test("candidate URLs: every path over HTTP, then over HTTPS"):
    val urls = Discovery.candidateUrls("localhost", 8080)
    assertEquals(urls.take(Discovery.Paths.size), Discovery.Paths.map("http://localhost:8080" + _))
    assertEquals(urls.drop(Discovery.Paths.size), Discovery.Paths.map("https://localhost:8080" + _))
    assertEquals(
      Discovery.Paths,
      Vector(
        "/openapi.json",
        "/openapi.yaml",
        "/v3/api-docs",
        "/swagger.json",
        "/v2/api-docs",
        "/docs/openapi.json",
        "/api-docs"
      )
    )
    assertEquals(Discovery.candidateUrls("::1", 80).head, "http://[::1]:80/openapi.json")

  test("on localhost the listening ports are tried; a spec on the second path is found, at most one per port"):
    val http = FakeHttpClient(
      Map(
        "http://localhost:8080/openapi.yaml" -> ok(yamlSpec, "application/yaml"),
        "http://localhost:8080/v3/api-docs" -> ok(jsonSpec),
        "https://localhost:8080/openapi.json" -> ok(jsonSpec)
      )
    )
    val prober = FakeProber(Map.empty)
    // 127.0.0.1:8080 and 0.0.0.0:9090 are reachable on localhost, 10.0.0.5:7000 is not
    val msgs = run(Target.default, http, prober, tcp(("0100007F", 8080), ("00000000", 9090), ("0500000A", 7000)))
    val found = specs(msgs)
    assertEquals(
      found.map(s => (s.host, s.port, s.url, s.label)),
      List(("localhost", 8080, "http://localhost:8080/openapi.yaml", s"localhost:8080 – $petstore"))
    )
    assertEquals(
      found.map(s => (s.title, s.version, s.spec.specVersion)),
      List(("Swagger Petstore", "1.0.7", SpecVersion.OpenApi30))
    )
    assertEquals(http.urls.filter(_.contains(":8080/")), Discovery.candidateUrls("localhost", 8080).take(2))
    assertEquals(http.urls.filter(_.contains(":9090/")).sorted, Discovery.candidateUrls("localhost", 9090).sorted)
    assert(!http.urls.exists(_.contains(":7000/")), http.urls)
    assertEquals(prober.started, 0)
    assertEquals((msgs.head, msgs.last), (DiscoveryProgress(0, 2), DiscoveryDone(1, None)))
    assertEquals(progress(msgs).map(_._1), List(0, 1, 2))

  test("HTTP is tried before HTTPS"):
    val both = FakeHttpClient(
      Map("http://localhost:8443/api-docs" -> ok(jsonSpec), "https://localhost:8443/openapi.json" -> ok(jsonSpec))
    )
    assertEquals(
      specs(run(Target.Host("localhost", Some(8443)), both)).map(_.url),
      List("http://localhost:8443/api-docs")
    )
    assertEquals(both.urls, Discovery.candidateUrls("localhost", 8443).take(7))
    val tls = FakeHttpClient(Map("https://localhost:8443/swagger.json" -> ok(jsonSpec)))
    assertEquals(
      specs(run(Target.Host("localhost", Some(8443)), tls)).map(_.url),
      List("https://localhost:8443/swagger.json")
    )
    assertEquals(tls.urls, Discovery.candidateUrls("localhost", 8443).take(11))

  test("a 2xx that is not a spec and an error status with a spec are ignored"):
    val base = "http://localhost:3000"
    val http = FakeHttpClient(
      Map(
        s"$base/openapi.json" -> ok("<!doctype html><html><body>App</body></html>", "text/html; charset=utf-8"),
        s"$base/openapi.yaml" -> ok("status: ok\n", "application/yaml"),
        s"$base/v3/api-docs" -> ok("""{"status":"ok"}"""),
        s"$base/swagger.json" -> Right(response(500, jsonSpec)),
        s"$base/v2/api-docs" -> ok("<html>no spec</html>", "text/plain"),
        s"$base/docs/openapi.json" -> ok(jsonSpec)
      )
    )
    val msgs = run(Target.Host("localhost", Some(3000)), http)
    assertEquals(specs(msgs).map(_.url), List(s"$base/docs/openapi.json"))
    assertEquals(msgs.last, DiscoveryDone(1, None))

  test("candidate bodies are read up to ProbeBytes; only a larger 2xx that is no HTML page is fetched in full"):
    val base = "http://localhost:3000"
    val padding = "a" * Discovery.ProbeBytes
    val bigSpec = ujson.write(ujson.read(jsonSpec).obj.addOne("x-padding" -> ujson.Str(padding)))
    val http = FakeHttpClient(
      Map(
        s"$base/openapi.json" -> Right(response(500, s"""{"error":"$padding"}""")),
        s"$base/openapi.yaml" -> ok(s"<html>$padding</html>", "text/html"),
        s"$base/v3/api-docs" -> ok(s"""{"data":"$padding"}"""),
        s"$base/swagger.json" -> ok(bigSpec)
      )
    )
    val msgs = run(Target.Host("localhost", Some(3000)), http)
    assertEquals(specs(msgs).map(s => (s.url, s.label)), List((s"$base/swagger.json", s"localhost:3000 – $petstore")))
    val full = HttpResponse.MaxBodyBytes
    assertEquals(
      http.urls.zip(http.limits),
      Vector(
        s"$base/openapi.json" -> Discovery.ProbeBytes,
        s"$base/openapi.yaml" -> Discovery.ProbeBytes,
        s"$base/v3/api-docs" -> Discovery.ProbeBytes,
        s"$base/v3/api-docs" -> full,
        s"$base/swagger.json" -> Discovery.ProbeBytes,
        s"$base/swagger.json" -> full
      )
    )

  test("a failure without an HTTP response skips the other paths of that scheme"):
    val http = FakeHttpClient(Map.empty, default = Left("empty reply from the server"))
    val msgs = run(Target.Host("localhost", Some(22)), http)
    assertEquals(http.urls, Vector("http://localhost:22/openapi.json", "https://localhost:22/openapi.json"))
    assertEquals(msgs.last, DiscoveryDone(0, Some("No OpenAPI spec on localhost (1 port tried)")))

  test("a remote host: the default ports are pre-checked, only open ones fetched, at most 16 at once"):
    val ip = Ipv4.of(10, 0, 0, 5)
    val prober = FakeProber(Map((ip, 8080) -> ProbeResult.Open, (ip, 443) -> ProbeResult.Refused), delayMs = 10)
    val http = FakeHttpClient(Map("http://10.0.0.5:8080/openapi.json" -> ok(jsonSpec)))
    val msgs = run(Target.Host("10.0.0.5", None), http, prober)
    assertEquals(prober.probes.map(_._2).sorted, Discovery.DefaultPorts)
    assert(prober.probes.forall(_._1 == ip), prober.probes)
    assertEquals(http.urls, Vector("http://10.0.0.5:8080/openapi.json"))
    assertEquals(specs(msgs).map(_.label), List(s"10.0.0.5:8080 – $petstore"))
    assertEquals(progress(msgs).last, (95, 95))
    assertEquals(msgs.last, DiscoveryDone(1, None))
    assert(prober.maxInFlight <= Discovery.Concurrency, prober.maxInFlight)
    assert(prober.maxInFlight > 1, prober.maxInFlight)

  test("host names are resolved for the pre-check; IPv6 hosts are fetched without it"):
    val ip = Ipv4.of(10, 0, 0, 7)
    val prober = FakeProber(Map((ip, 8000) -> ProbeResult.Open))
    val http = FakeHttpClient(Map("http://api.local:8000/openapi.json" -> ok(jsonSpec)))
    val lookup: Discovery.Lookup = h => if h == "api.local" then Right(Some(ip)) else Left(s"Cannot resolve $h")
    val msgs = run(Target.Host("api.local", None), http, prober, lookup = lookup)
    assertEquals(specs(msgs).map(_.label), List(s"api.local:8000 – $petstore"))
    assert(prober.probes.nonEmpty && prober.probes.forall(_._1 == ip), prober.probes)
    assertEquals(
      run(Target.Host("nowhere.invalid", None), http, lookup = lookup),
      List(DiscoveryDone(0, Some("Cannot resolve nowhere.invalid")))
    )
    val v6 = FakeProber(Map.empty)
    val v6Http = FakeHttpClient(Map("http://[fd00::5]:8080/openapi.json" -> ok(jsonSpec)))
    assertEquals(
      specs(run(Target.Host("fd00::5", Some(8080)), v6Http, v6)).map(_.label),
      List(s"[fd00::5]:8080 – $petstore")
    )
    assertEquals(v6.started, 0)

  test("without a spec, DiscoveryDone says why"):
    assertEquals(
      run(Target.Host("10.0.0.5", None), FakeHttpClient(Map.empty)).last,
      DiscoveryDone(0, Some("No open port on 10.0.0.5 (95 ports tried)"))
    )
    assertEquals(
      run(Target.default, FakeHttpClient(Map.empty)),
      List(DiscoveryProgress(0, 0), DiscoveryDone(0, Some("No listening TCP ports on localhost")))
    )
    assertEquals(
      run(Target.default, FakeHttpClient(Map.empty), traffic = FakeTrafficSource(tables = Map.empty)),
      List(DiscoveryDone(0, Some("cannot read tcp")))
    )
    assertEquals(
      run(Target.default, FakeHttpClient(Map.empty), traffic = tcp(("00000000", 8080), ("00000000", 9090))).last,
      DiscoveryDone(0, Some("No OpenAPI spec on localhost (2 ports tried)"))
    )

  test("a port whose spec is nested too deeply or whose check fails doesn't stop the others"):
    val deep = s"""{"openapi": "3.0.0", "info": {}, "paths": {}, "x": ${"[" * 100000}${"]" * 100000}}"""
    val fake = FakeHttpClient(
      Map("http://localhost:8080/openapi.json" -> ok(deep), "http://localhost:9090/openapi.json" -> ok(jsonSpec))
    )
    val http = new HttpClient:
      def send(req: HttpRequest, timeout: FiniteDuration, maxBytes: Int): Either[String, HttpResponse] =
        if req.url.contains(":7070/") then throw IllegalStateException("broken client") else fake.send(req, timeout)
    val listening = tcp(("00000000", 7070), ("00000000", 8080), ("00000000", 9090))
    val msgs = SyncJobs.run(
      Discovery.JobKey,
      Discovery.discoverJob(Target.default, http, FakeProber(Map.empty), listening, h => Left(h))
    )
    assertEquals(specs(msgs).map(_.url), List("http://localhost:9090/openapi.json"))
    assertEquals(msgs.last, DiscoveryDone(1, None))
    assertEquals(progress(msgs).map(_._1), List(0, 1, 2, 3))
    assert(fake.urls.contains("https://localhost:8080/api-docs"), fake.urls)

  test("a spec URL is fetched directly"):
    val url = "http://api.local:9000/spec/v1.yaml"
    val http = FakeHttpClient(Map(url -> ok(yamlSpec, "text/yaml")))
    val prober = FakeProber(Map.empty)
    val msgs = run(Target.SpecUrl(url), http, prober, FakeTrafficSource(tables = Map.empty))
    val spec = SpecLoader.load(yamlSpec, url).flatMap(OpenApiParser.parse(_, Some(url))).fold(fail(_), identity)
    assertEquals(
      msgs,
      List(
        DiscoveryProgress(0, 1),
        SpecFound(DiscoveredSpec("api.local", 9000, url, "Swagger Petstore", "1.0.7", spec)),
        DiscoveryProgress(1, 1),
        DiscoveryDone(1, None)
      )
    )
    assertEquals((http.urls, prober.started), (Vector(url), 0))

  test("a spec URL that fails names the URL and the reason"):
    def done(answer: Either[String, HttpResponse]) =
      run(Target.SpecUrl("https://h/x.json"), FakeHttpClient(Map("https://h/x.json" -> answer))).last
    assertEquals(done(Right(FakeHttpClient.notFound)), DiscoveryDone(0, Some("https://h/x.json: HTTP 404")))
    assertEquals(done(Left("cannot connect")), DiscoveryDone(0, Some("https://h/x.json: cannot connect")))
    assertEquals(
      done(ok("""{"a": 1}""")),
      DiscoveryDone(0, Some("https://h/x.json: not an OpenAPI document: no \"openapi\" or \"swagger\" field"))
    )
    assertEquals(done(ok("<html/>", "text/html")), DiscoveryDone(0, Some("https://h/x.json: an HTML page, not a spec")))
    assertEquals(
      done(ok(jsonSpec).map(_.copy(truncated = true))),
      DiscoveryDone(0, Some("https://h/x.json: larger than 32.0 MiB, not a spec"))
    )

  test("a cancelled discovery checks no more ports"):
    val prober = FakeProber(Map.empty)
    val emitted = List.newBuilder[FeatureMsg]
    val ctx = new JobContext:
      def emit(msg: FeatureMsg): Unit = emitted += msg
      def isCancelled: Boolean = true
    Discovery.discoverJob(Target.Host("10.0.0.5", None), FakeHttpClient(Map.empty), prober, tcp())(ctx)
    assertEquals(prober.started, 0)
    assertEquals(progress(emitted.result()), List((0, 95)))

  test("a spec is neither fetched, nor loaded, nor parsed once its job is cancelled"):
    val url = "http://h/openapi.json"
    // the checks come before the download, before the load and before the parse
    for cancelledAt <- 1 to 3 do
      val http = FakeHttpClient(Map(url -> ok(jsonSpec)))
      var checks = 0
      val ctx = new JobContext:
        def emit(msg: FeatureMsg): Unit = ()
        def isCancelled: Boolean =
          checks += 1
          checks == cancelledAt
      assertEquals(Discovery.fetchSpec(http, url, ctx), Left(s"$url: cancelled"), cancelledAt)
      assertEquals(http.urls.size, if cancelledAt == 1 then 0 else 1, cancelledAt)
    val all = FakeHttpClient(Map(url -> ok(jsonSpec)))
    val live = new JobContext:
      def emit(msg: FeatureMsg): Unit = ()
      def isCancelled: Boolean = false
    assert(Discovery.fetchSpec(all, url, live).isRight)

  test("a large candidate body is not fetched in full once the job is cancelled"):
    val url = "http://localhost:3000/openapi.json"
    val big = "a" * Discovery.ProbeBytes
    val http = FakeHttpClient(Map(url -> ok(s"""{"data":"$big"}""")))
    val ctx = new JobContext:
      def emit(msg: FeatureMsg): Unit = ()
      def isCancelled: Boolean = http.urls.nonEmpty
    Discovery.discoverJob(Target.Host("localhost", Some(3000)), http, FakeProber(Map.empty), tcp())(ctx)
    assertEquals(http.limits, Vector(Discovery.ProbeBytes))

  test("bodies fetched in full are read one at a time; a job cancelled while it waits fetches nothing"):
    val url = "http://h/openapi.json"
    val reading = CountDownLatch(1)
    val finish = CountDownLatch(1)
    val firstHttp = FakeHttpClient(Map(url -> ok(jsonSpec)))
    val first = new JobContext:
      def emit(msg: FeatureMsg): Unit = ()
      // once it has the body, it stays in the check before the load, as long as a parse would take
      def isCancelled: Boolean =
        if firstHttp.urls.nonEmpty then
          reading.countDown()
          finish.await()
        false
    val secondHttp = FakeHttpClient(Map(url -> ok(jsonSpec)))
    @volatile var cancelled = false
    val second = new JobContext:
      def emit(msg: FeatureMsg): Unit = ()
      def isCancelled: Boolean = cancelled
    var firstResult = Option.empty[Either[String, ApiSpec]]
    var secondResult = Option.empty[Either[String, ApiSpec]]
    val firstJob = Thread(() => firstResult = Some(Discovery.fetchSpec(firstHttp, url, first)))
    val secondJob = Thread(() => secondResult = Some(Discovery.fetchSpec(secondHttp, url, second)))
    firstJob.start()
    val started = reading.await(5, TimeUnit.SECONDS)
    secondJob.start()
    Thread.sleep(100)
    cancelled = true
    finish.countDown()
    firstJob.join()
    secondJob.join()
    assert(started)
    assert(firstResult.exists(_.isRight), firstResult)
    assertEquals(secondResult, Some(Left(s"$url: cancelled")))
    assertEquals(secondHttp.urls, Vector.empty[String])

  test("the label is host:port – title version"):
    val spec =
      OpenApiParser.parse(ujson.read("""{"openapi":"3.0.0","info":{},"paths":{}}"""), None).fold(fail(_), identity)
    assertEquals(DiscoveredSpec("::1", 8080, "u", "", "", spec).label, "[::1]:8080 – (untitled)")
    assertEquals(DiscoveredSpec("h", 80, "u", "API", "", spec).label, "h:80 – API")
