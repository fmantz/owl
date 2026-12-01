// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import java.util.concurrent.{Executors, LinkedBlockingQueue, ThreadFactory, ThreadPoolExecutor, TimeUnit}
import java.util.concurrent.atomic.{AtomicInteger, AtomicLong, AtomicReference}

import scala.collection.immutable.BitSet
import scala.collection.mutable
import scala.util.control.NonFatal

import owl.app.{FeatureMsg, JobContext}
import owl.sys.{ArpCache, ProcNetArp}

/** What a scan probes: every host of `target` on `ports`, with at most `concurrency` connections open at once, each
  * given `timeoutMs` milliseconds to connect.
  */
final case class ScanConfig(target: ScanTarget, ports: PortSpec, concurrency: Int = 256, timeoutMs: Int = 500)

/** The hosts a scan covers. */
enum ScanTarget:
  /** The live hosts of a subnet, found in the ARP cache and by a sweep. */
  case Subnet(cidr: Cidr)

  /** Fixed hosts, e.g. this machine's own addresses: live without a sweep. */
  case Hosts(ips: Vector[Ipv4])

/** The messages of a scan: `ScanStarted` first, then `HostFound` and `ScanProgress` as results come in, and
  * `ScanFinished` last.
  */
enum ScanMsg extends FeatureMsg:
  /** The scan covers `total` addresses. */
  case ScanStarted(total: Long)

  /** News about a live host; a later message for the same IP adds to the earlier ones, see [[HostTable.merge]]. */
  case HostFound(host: HostInfo)

  /** `done` of the `total` addresses are scanned. */
  case ScanProgress(done: Long, total: Long)

  /** The scan is over: it ran to the end, or it `stopped` early because it was cancelled. */
  case ScanFinished(stopped: Boolean)

/** The host and port scan, without root: TCP connects only. */
object Scanner:
  /** The ports the liveness sweep tries on an address, in order, until one answers. */
  val SweepPorts: Vector[Int] = Vector(80, 443, 22, 445, 3389)

  /** The number of ports of a live host one work item probes; small items spread a host over many threads. */
  val ChunkSize = 8

  /** The most reverse lookups in flight at once, over all scans. */
  val LookupThreads = 32

  /** How often the job looks at cancellation, in milliseconds. */
  private val PollMillis = 20L

  /** The least time between two [[ScanMsg.ScanProgress]]es, in milliseconds, so that each doesn't redraw the screen. */
  private val ProgressMillis = 150L

  /** The scan as a job: [[run]]s with the ARP cache of `net` (a scan without it still works). */
  /** The reverse lookups of all scans, on threads that end after a while without work. A lookup ignores cancellation
    * and may hang for the resolver's timeout, so it runs here rather than on a scan's worker: no worker waits for a
    * name, so slow lookups hold up neither the sweep nor the port probes, a stopped scan's workers end at once, and a
    * lookup left hanging holds one of these threads instead of a new one for each scan.
    */
  private lazy val lookups =
    val pool = ThreadPoolExecutor(
      LookupThreads,
      LookupThreads,
      10L,
      TimeUnit.SECONDS,
      LinkedBlockingQueue[Runnable](),
      DaemonThreads("owl-lookup")
    )
    pool.allowCoreThreadTimeOut(true)
    pool

  def job(cfg: ScanConfig, net: NetSource, prober: PortProber, resolver: Resolver): JobContext => Unit = ctx =>
    run(cfg, () => net.arpTable().map(ProcNetArp.parseCache).getOrElse(ArpCache(Vector.empty)), prober, resolver, ctx)

  /** Scans `cfg.target` and reports it to `ctx` as [[ScanMsg]]s; all messages are emitted on the calling thread.
    *
    * A [[ScanTarget.Subnet]] is scanned as follows:
    *
    *   1. The neighbours `arp` reads inside the subnet are live hosts from the start.
    *   1. Every other address is swept with the [[SweepPorts]]; an open or a refused connect proves the host alive. The
    *      probes make the kernel resolve an address on the link, so once the first one times out, `arp` is read again:
    *      a neighbour that drops the probes shows up in it and is alive, and an address left unresolved has no host, so
    *      the other sweep ports are skipped. An address it doesn't know, e.g. one of a routed subnet, is swept on the
    *      other ports and looked up once more after them. A swept host gets its MAC from these reads as well. The
    *      workers share the reads: one that began after the address's probe was sent serves it, except that only one
    *      that began after the first probe timed out tells that the address is unresolved.
    *   1. The live hosts are probed on all ports of `cfg.ports`, before the sweep goes on.
    *   1. Each live host is reverse-resolved, on a pool of [[LookupThreads]] shared by all scans; the workers go on
    *      meanwhile, and the scan is complete once the last lookup is done.
    *
    * The hosts of a [[ScanTarget.Hosts]] are live from the start, without a MAC: `arp` is not read and nothing is
    * swept. Each is probed on all ports and reverse-resolved.
    *
    * An address counts as scanned once it is found dead, or once its ports and name are done. The probes run on a pool
    * of at most `cfg.concurrency` threads, started as the work needs them and shut down before `run` returns, so at
    * most that many connections are open at once. A cancelled `ctx` stops the scan within about one probe; a reverse
    * lookup in progress is dropped and left to end on the shared pool, and those still queued are skipped.
    */
  def run(cfg: ScanConfig, arp: () => ArpCache, prober: PortProber, resolver: Resolver, ctx: JobContext): Unit =
    Scan(cfg, arp, prober, resolver, ctx).run()

  /** A live host whose ports are being probed: the scan's `ports`, shared by all hosts, without those in `skip`, which
    * the sweep already tried.
    */
  private final class Host(
      val ip: Ipv4,
      ports: Vector[Int],
      val skip: Set[Int],
      val mac: Option[String],
      found: Vector[Int]
  ):
    /** The index in `ports` of the next chunk to hand out; guarded by the [[Scan]]. */
    var next = 0
    val chunksLeft = AtomicInteger((ports.size + ChunkSize - 1) / ChunkSize)
    private val open = mutable.ArrayBuffer.from(found)

    def addOpen(ports: Seq[Int]): Unit = synchronized(open ++= ports)
    def openPorts: Vector[Int] = synchronized(open.toVector.sorted)

    /** True if no port is left to probe. */
    def nothingToProbe: Boolean = ports.forall(skip)

  /** The MACs and the unresolved IPs of an ARP cache read that began at `at` ([[System.nanoTime]]). */
  private final case class ArpRead(at: Long, macs: Map[Ipv4, String], unresolved: Set[Ipv4])

  /** What a [[Scan]] starts from: the `total` addresses, the first ARP cache read (a subnet only), the `neighbours` it
    * found inside the subnet, the `fixed` hosts that are live without a sweep, and the `addresses` to sweep.
    */
  private final case class Seed(
      total: Long,
      arp: Option[ArpRead],
      neighbours: Map[Ipv4, String],
      fixed: Vector[Ipv4],
      addresses: Iterator[Ipv4]
  )

  /** One run of [[Scanner.run]]. The workers put their results into `results`; only the job thread emits them. */
  private final class Scan(
      cfg: ScanConfig,
      arp: () => ArpCache,
      prober: PortProber,
      resolver: Resolver,
      ctx: JobContext
  ):
    private val seed = cfg.target match
      case ScanTarget.Subnet(cidr) =>
        val read = readArp()
        Seed(cidr.size, Some(read), read.macs.filter((ip, _) => cidr.contains(ip)), Vector.empty, cidr.hosts)
      case ScanTarget.Hosts(ips) =>
        val fixed = ips.distinct
        Seed(fixed.size.toLong, None, Map.empty, fixed, Iterator.empty)
    private val total = seed.total
    private val fixed = seed.fixed
    private val threads = cfg.concurrency.max(1)
    private val timeoutMs = cfg.timeoutMs.max(1)
    private val ports = cfg.ports.ports
    private val wanted = BitSet.fromSpecific(ports)

    /** The latest ARP cache read, shared by the workers; replaced under `arpLock`. */
    @volatile private var lastArp = seed.arp
    private val arpLock = Object()
    private val macs = seed.neighbours

    private val results = LinkedBlockingQueue[HostInfo]()
    private val done = AtomicLong(0)
    private val failure = AtomicReference[Throwable]()
    private val pool = Executors.newFixedThreadPool(threads, DaemonThreads("owl-scan"))
    @volatile private var stopping = false

    /** True once no address is left and no worker is busy; the scan is complete once `naming` is 0 as well. */
    @volatile private var complete = false

    /** The reverse lookups queued or running; each puts its host into `results` before it counts down. */
    private val naming = AtomicInteger(0)

    // the work not handed out yet, the workers started (`run` starts the first) and those busy with an item; guarded
    // by `this`
    private val addresses = seed.addresses
    private val live = mutable.Queue.empty[Host]
    private var workers = 1
    private var busy = 0

    private def cancelled: Boolean = stopping || ctx.isCancelled

    def run(): Unit =
      val stopped =
        try
          ctx.emit(ScanMsg.ScanStarted(total))
          macs.toVector.sortBy(_._1).foreach((ip, mac) => ctx.emit(ScanMsg.HostFound(found(ip, mac = Some(mac)))))
          fixed.foreach(ip => ctx.emit(ScanMsg.HostFound(found(ip, mac = None))))
          addFixed()
          pool.execute(() => work())
          relay()
        catch case _: InterruptedException => true
        finally shutdown()
      Option(failure.get).foreach(e => throw e)
      ctx.emit(ScanMsg.ScanFinished(stopped))

    /** Emits the workers' results and the progress until the scan is complete or `ctx` is cancelled; true if cancelled.
      * The results are merged per host and come, like the progress, at most every [[ProgressMillis]], so that a host
      * with thousands of open ports doesn't flood the UI with a message per chunk; both come once more when the scan is
      * complete, and the results also when it is cancelled.
      */
    private def relay(): Boolean =
      var reported = 0L
      var emittedAt = System.nanoTime()
      val pending = mutable.TreeMap.empty[Ipv4, HostInfo]
      var outcome = Option.empty[Boolean]
      while outcome.isEmpty do
        // all lookups are queued before the workers are done, so once both are, every result is in `results`
        val finished = complete && naming.get == 0
        // read before the results, so that the progress never counts a host whose results are still queued
        val scanned = done.get
        val first = if finished then results.poll() else results.poll(PollMillis, TimeUnit.MILLISECONDS)
        if first != null then
          (Iterator(first) ++ Iterator.continually(results.poll()).takeWhile(_ != null)).foreach(hold(pending, _))
        if ctx.isCancelled || failure.get != null then outcome = Some(true)
        else if finished then outcome = Some(false)
        val now = System.nanoTime()
        val due = now - emittedAt >= ProgressMillis * 1000000L
        // the held results go first, so that the progress never counts a host whose results are still held
        if pending.nonEmpty && (due || outcome.isDefined) then
          pending.valuesIterator.foreach(h =>
            ctx.emit(ScanMsg.HostFound(h.copy(openPorts = h.openPorts.distinct.sorted)))
          )
          pending.clear()
          emittedAt = now
        if scanned != reported && (due || finished) then
          reported = scanned
          emittedAt = now
          ctx.emit(ScanMsg.ScanProgress(scanned, total))
      outcome.contains(true)

    /** Adds `info` to the `pending` results, merged as [[HostTable.merge]] merges it. */
    private def hold(pending: mutable.TreeMap[Ipv4, HostInfo], info: HostInfo): Unit =
      pending.updateWith(info.ip) {
        case None    => Some(info)
        case Some(o) =>
          Some(
            HostInfo(info.ip, info.hostname.orElse(o.hostname), info.mac.orElse(o.mac), o.openPorts ++ info.openPorts)
          )
      }
      ()

    /** Queues the [[fixed]] hosts for their ports; without ports to probe they are finished at once. */
    private def addFixed(): Unit =
      val hosts = fixed.map(Host(_, ports, Set.empty, None, Vector.empty))
      if ports.isEmpty then hosts.foreach(finish)
      else
        synchronized:
          live ++= hosts
          ()

    private def shutdown(): Unit =
      stopping = true
      synchronized(notifyAll())
      // no shutdownNow: the workers stop by themselves, and interrupting a thread that wakes from Thread.sleep can kill
      // a Scala Native process with SIGPIPE (the interrupt writes to the sleep's pipe as it is closed)
      pool.shutdown()
      // a probe in progress ends within its timeout; the interrupt flag is cleared, since the job is ending anyway
      Thread.interrupted()
      try pool.awaitTermination(timeoutMs + 1000L, TimeUnit.MILLISECONDS)
      catch case _: InterruptedException => ()
      ()

    /** Starts another worker; if that fails, e.g. because the scan is over, the running workers go on alone. */
    private def startWorker(): Unit =
      try pool.execute(() => work())
      catch case NonFatal(_) => synchronized(workers -= 1)

    /** A worker: runs work items until there are none left. Workers start on demand, because Scala Native takes
      * milliseconds to start a thread: one that takes an item while every other worker is busy and more work waits
      * starts another, up to `threads`.
      */
    private def work(): Unit =
      try
        var item = next(afterItem = false)
        while item.isDefined do
          val (task, grow) = item.get
          if grow then startWorker()
          try task()
          catch
            case NonFatal(e) =>
              failure.compareAndSet(null, e)
              stopping = true
          item = next(afterItem = true)
      catch case _: InterruptedException => ()

    /** The next work item, after the worker's previous one if `afterItem`: the ports of a live host, else the sweep of
      * the next address; with it whether to start another worker. None once the scan is cancelled or complete.
      */
    private def next(afterItem: Boolean): Option[(() => Unit, Boolean)] = synchronized:
      if afterItem then busy -= 1
      var item = Option.empty[() => Unit]
      var over = false
      while item.isEmpty && !over do
        if cancelled then over = true
        else if live.nonEmpty then
          val host = live.head
          val from = host.next
          host.next += ChunkSize
          if host.next >= ports.size then live.dequeue()
          item = Some(() => probePorts(host, from))
        else if addresses.hasNext then
          val ip = addresses.next()
          item = Some(() => sweep(ip))
        else if busy == 0 then
          complete = true
          over = true
        else wait()
      if over then
        notifyAll()
        None
      else
        busy += 1
        val grow = busy == workers && workers < threads && (live.nonEmpty || addresses.hasNext)
        if grow then workers += 1
        item.map((_, grow))

    /** Finds out if `ip` is alive: an ARP neighbour is, any other address if one of the [[SweepPorts]] answers or the
      * ARP cache knows it after the sweep. One the cache leaves unresolved after the first probe timed out is dead.
      */
    private def sweep(ip: Ipv4): Unit =
      val tried = mutable.ArrayBuffer.empty[Int]
      var mac = macs.get(ip)
      var alive = mac.isDefined
      var unresolved = false
      var open = Vector.empty[Int]
      var lastProbe = System.nanoTime()
      val todo = SweepPorts.iterator
      while !alive && !unresolved && todo.hasNext && !cancelled do
        val port = todo.next()
        lastProbe = System.nanoTime()
        val result = probe(ip, port)
        tried += port
        alive = result.isAlive
        if result == ProbeResult.Open && wanted(port) then open :+= port
        if result == ProbeResult.Timeout && tried.size == 1 && !cancelled then
          val timedOut = System.nanoTime()
          // a read that began after the probe was sent shows a neighbour the kernel resolved for it
          var read = arpRead(since = lastProbe)
          // a neighbour answers the kernel's ARP request within the timeout, so only a read after it tells that the
          // address has no host
          if read.unresolved.contains(ip) && read.at - timedOut < 0 then read = arpRead(since = timedOut)
          mac = read.macs.get(ip)
          alive = mac.isDefined
          unresolved = read.unresolved.contains(ip)
      if mac.isEmpty && !unresolved && !cancelled then
        mac = arpRead(since = lastProbe).macs.get(ip)
        alive ||= mac.isDefined
      if !cancelled then
        if !alive then done.incrementAndGet()
        else
          if !macs.contains(ip) then results.offer(found(ip, mac = mac, ports = open))
          val host = Host(ip, ports, tried.toSet, mac, open)
          if host.nothingToProbe then finish(host)
          else
            synchronized:
              live.enqueue(host)
              notifyAll()

    /** Probes the chunk of `ports` that starts at `from`, except the ports `host` skips. */
    private def probePorts(host: Host, from: Int): Unit =
      val chunk = (from until (from + ChunkSize).min(ports.size)).iterator.map(ports).filterNot(host.skip)
      val open = chunk.takeWhile(_ => !cancelled).filter(probe(host.ip, _) == ProbeResult.Open).toVector
      if open.nonEmpty then
        host.addOpen(open)
        results.offer(found(host.ip, mac = host.mac, ports = open))
      if !cancelled && host.chunksLeft.decrementAndGet() == 0 then finish(host)

    /** Reverse-resolves `host` on the [[lookups]] pool and then reports it complete, unless the scan is cancelled
      * first; the worker doesn't wait for the name.
      */
    private def finish(host: Host): Unit =
      def report(name: Option[String]): Unit =
        if !cancelled then
          results.offer(HostInfo(host.ip, name, host.mac, host.openPorts))
          done.incrementAndGet()
      if !cancelled then
        naming.incrementAndGet()
        try
          lookups.execute: () =>
            try
              if !cancelled then
                report(
                  try resolver.reverse(host.ip)
                  catch case NonFatal(_) => None
                )
            finally naming.decrementAndGet()
        catch
          case NonFatal(_) =>
            report(None)
            naming.decrementAndGet()
        ()

    /** An ARP cache read that began at `since` or later. A read is shared: the cache is read again only if no worker
      * has read it since, so a sweep of many dead addresses doesn't read and parse it for each.
      */
    private def arpRead(since: Long): ArpRead =
      def fresh = lastArp.filter(_.at - since >= 0)
      val read = fresh.getOrElse:
        arpLock.synchronized:
          fresh.getOrElse:
            val read = readArp()
            lastArp = Some(read)
            read
      read

    /** The complete entries of the ARP cache now, by IP, and its unresolved IPs; none if it cannot be read. */
    private def readArp(): ArpRead =
      val at = System.nanoTime()
      val cache =
        try arp()
        catch case NonFatal(_) => ArpCache(Vector.empty)
      ArpRead(at, cache.entries.reverseIterator.map(e => e.ip -> e.mac).toMap, cache.unresolved)

    private def probe(ip: Ipv4, port: Int): ProbeResult =
      try prober.probe(ip, port, timeoutMs)
      catch case NonFatal(e) => ProbeResult.Error(Option(e.getMessage).getOrElse(e.toString))

    private def found(ip: Ipv4, mac: Option[String], ports: Vector[Int] = Vector.empty): HostInfo =
      HostInfo(ip, None, mac, ports)

  /** Makes daemon threads named `prefix-1`, `prefix-2`, … */
  private final class DaemonThreads(prefix: String) extends ThreadFactory:
    private val count = AtomicInteger(0)

    def newThread(r: Runnable): Thread =
      val t = Thread(r, s"$prefix-${count.incrementAndGet()}")
      t.setDaemon(true)
      t
