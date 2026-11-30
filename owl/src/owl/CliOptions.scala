// Created by Claude Code
// Checked by Florian Mantz
package owl

import owl.app.FeatureId

/** Parsed command line. Subnet and port specs stay raw strings; the Network feature validates them. */
final case class CliOptions(
    feature: FeatureId = FeatureId.Files,
    path: Option[String] = None,
    subnet: Option[String] = None,
    ports: Option[String] = None,
    host: Option[String] = None,
    help: Boolean = false
)

object CliOptions:
  val usage: String =
    """Usage: owl [--feature files|net|proc|rest] [--path <dir>] [--subnet <cidr>] [--ports <spec>] [--host <host[:port]>]
      |
      |All options are optional. They set the start feature and that feature's initial values.
      |
      |  --feature <name>        start feature: files, net, proc or rest (default: files)
      |  --path <dir>            start directory of Files (default: current directory)
      |  --subnet <cidr>         subnet to scan in Network, e.g. 192.168.1.0/24 (default: auto-detected)
      |  --ports <spec>          ports to scan in Network: e.g. 22,80,8000-8100, common or all (default: common)
      |  --host <host[:port]>    host of the REST feature
      |  -h, --help              show this help and exit
      |
      |Values may also be given as --option=value.""".stripMargin

  private val valueOptions = Set("--feature", "--path", "--subnet", "--ports", "--host")
  private val flagOptions = Set("--help", "-h")

  /** Parses `args`, accepting both `--opt value` and `--opt=value`. Returns a readable message on error. */
  def parse(args: Seq[String]): Either[String, CliOptions] =
    @annotation.tailrec
    def loop(rest: List[String], acc: CliOptions): Either[String, CliOptions] = rest match
      case Nil                                                      => Right(acc)
      case flag :: tail if flagOptions(flag)                        => loop(tail, acc.copy(help = true))
      case arg :: tail if arg.startsWith("--") && arg.contains('=') =>
        val (name, value) = arg.splitAt(arg.indexOf('='))
        if valueOptions(name) then
          set(acc, name, value.drop(1)) match
            case Right(next) => loop(tail, next)
            case left        => left
        else if flagOptions(name) then Left(s"option $name takes no value")
        else Left(s"unknown option: $name")
      case name :: tail if valueOptions(name) =>
        tail match
          case value :: more if !value.startsWith("--") =>
            set(acc, name, value) match
              case Right(next) => loop(more, next)
              case left        => left
          case _ => Left(s"missing value for $name")
      case arg :: _ if arg.startsWith("-") => Left(s"unknown option: $arg")
      case arg :: _                        => Left(s"unexpected argument: $arg")
    loop(args.toList, CliOptions())

  private def set(acc: CliOptions, name: String, value: String): Either[String, CliOptions] =
    if value.isEmpty then Left(s"missing value for $name")
    else
      name match
        case "--feature" =>
          FeatureId
            .fromCli(value)
            .map(f => acc.copy(feature = f))
            .toRight(s"unknown feature: $value (expected one of ${FeatureId.values.map(_.cliName).mkString(", ")})")
        case "--path"   => Right(acc.copy(path = Some(value)))
        case "--subnet" => Right(acc.copy(subnet = Some(value)))
        case "--ports"  => Right(acc.copy(ports = Some(value)))
        case "--host"   => Right(acc.copy(host = Some(value)))
        case other      => Left(s"unknown option: $other")
