import org.scalajs.jsenv.nodejs.NodeJSEnv
import org.scalajs.linker.interface.ESVersion

// io.tritium is deliberate: setun is the emulator substrate for the
// future tritium balanced ternary engine, which owns the org.
ThisBuild / organization := "io.tritium"
ThisBuild / version      := "0.1.0-SNAPSHOT"
ThisBuild / scalaVersion := scala3

lazy val scala3 = "3.7.1"

// Coverage rides Scala 3's built-in instrumentation (sbt-scoverage has
// no sbt 2 release yet): -Dcoverage=true instruments main sources, and
// root/coverageReport aggregates the modules' data into
// target/coverage-report/cobertura.xml (what CI hands to Codecov).
//
// The data files are side effects sbt's build cache can't see, so a
// cache-hit compile/test silently produces none: coverage runs need a
// cold build cache and a fresh target (and `clean` is NOT a substitute
// — sbt restores compile outputs without re-emitting the data). Local
// recipe:
//
//   sbt shutdown; rm -rf target
//   sbt --server --batch --sbt-cache "$(mktemp -d)" -Dcoverage=true \
//     "testFull; coverageReport"
val coverageOn = sys.props.get("coverage").contains("true")

val commonSettings = Seq(
  libraryDependencies += "org.scalameta" %% "munit" % "1.1.1" % Test,
  scalacOptions ++= Seq("-deprecation", "-feature", "-Wunused:all"),
)

// JVM only: the coverage Invoker writes its measurements to local files,
// and Scala.js tests run in Node, where Test / fork doesn't apply.
val coverageSettings = Seq(
  Compile / compile / scalacOptions ++= (
    if coverageOn then Seq(s"-coverage-out:${(target.value / "coverage").getAbsolutePath}")
    else Nil
  ),
  // the coverage Invoker dedupes measurement writes per JVM, so tests
  // must not run inside the long-lived sbt server (a second run there
  // would record nothing after clean wiped the data files)
  Test / fork := coverageOn
)

// Each module builds for the JVM (`core`, `machine`) and for Scala.js
// (`coreJS`, `machineJS`) from the same sources.
lazy val core = (projectMatrix in file("modules/core"))
  .settings(commonSettings)
  .settings(name := "setun-core")
  .jvmPlatform(scalaVersions = Seq(scala3), settings = coverageSettings)
  .jsPlatform(scalaVersions = Seq(scala3))

lazy val machine = (projectMatrix in file("modules/machine"))
  .dependsOn(core)
  .settings(commonSettings)
  .settings(name := "setun-machine")
  .jvmPlatform(scalaVersions = Seq(scala3), settings = coverageSettings)
  .jsPlatform(scalaVersions = Seq(scala3))

// The browser page (Laminar), Scala.js only. `web/site` assembles the
// finished static site — the optimised page as JavaScript (main.js) and as
// WebAssembly (wasm/), the converter for blog posts (converter.js), plus
// modules/web/static — in target/site, which is
// exactly what gets published. index.html picks one of the two.
val site = taskKey[File]("Build the static site into target/site")

lazy val web = (project in file("modules/web"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(machine.js(scala3))
  .settings(commonSettings)
  .settings(
    name := "setun-web",
    publish / skip := true,
    libraryDependencies += "com.raquo" %% "laminar" % "17.2.1",
    scalaJSUseMainModuleInitializer := true,
    Compile / mainClass := Some("setun.web.Main"),
    // uncached: writes outside the task's tracked outputs
    site := Def.uncached {
      val report = (Compile / fullLinkJS).value.data
      val jsDir = (Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value
      val out = (ThisBuild / baseDirectory).value / "target" / "site"
      IO.delete(out)
      IO.copyDirectory(baseDirectory.value / "static", out)
      report.publicModules.foreach: m =>
        IO.copyFile(jsDir / m.moduleFileName, out / m.moduleFileName)
      val _ = (LocalProject("webWasm") / Compile / fullLinkJS).value
      val wasmDir = (LocalProject("webWasm") / Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value
      // the module, its loader and the .wasm file, which belong together
      (wasmDir * ("*.js" || "*.wasm")).get().foreach: f =>
        IO.copyFile(f, out / "wasm" / f.getName)
      val converter = (LocalProject("webConverter") / Compile / fullLinkJS).value.data
      val converterDir = (LocalProject("webConverter") / Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value
      converter.publicModules.foreach: m =>
        IO.copyFile(converterDir / m.moduleFileName, out / "converter.js")
      streams.value.log.info(s"site -> $out")
      out
    },
  )

// The same page and the same sources, linked to WebAssembly. Its tests are
// those of all three modules, run as WebAssembly (Node 22 with a little help
// from node22.cjs, Node 25 and newer without).
lazy val webWasm = (project in file("modules/web-wasm"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(web)
  .settings(commonSettings)
  .settings(
    name := "setun-web-wasm",
    publish / skip := true,
    scalaJSUseMainModuleInitializer := true,
    Compile / mainClass := Some("setun.web.Main"),
    scalaJSLinkerConfig ~= (_
      .withModuleKind(ModuleKind.ESModule)
      .withESFeatures(_.withESVersion(ESVersion.ES2022).withUseWebAssembly(true))),
    Test / jsEnv := Def.uncached(NodeJSEnv(NodeJSEnv.Config()
      .withArgs(List("--require", (baseDirectory.value / "node22.cjs").getAbsolutePath)))),
    Test / unmanagedSourceDirectories ++= Seq("core", "machine", "web")
      .map(m => (ThisBuild / baseDirectory).value / "modules" / m / "src" / "test" / "scala"),
  )

// The converter for blog posts (converter.html), linked by itself: it uses a
// few of the page's sources, and a reader shouldn't have to load the rest.
lazy val webConverter = (project in file("modules/web-converter"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(web)
  .settings(commonSettings)
  .settings(
    name := "setun-web-converter",
    publish / skip := true,
    scalaJSUseMainModuleInitializer := true,
    Compile / mainClass := Some("setun.web.Converter"),
  )

lazy val coverageReport =
  taskKey[Unit]("Aggregate -coverage-out data into a Cobertura XML report")

lazy val root = (project in file("."))
  .aggregate((core.projectRefs ++ machine.projectRefs ++ Seq[ProjectReference](web, webWasm, webConverter))*)
  .settings(
    name := "setun",
    publish / skip := true,
    // uncached: the measurement files written at test runtime are not
    // tracked task inputs, so the report must regenerate every run
    coverageReport := Def.uncached {
      import scoverage.reporter.{CoberturaXmlWriter, CoverageAggregator}
      val dataDirs = Seq((core.jvm(scala3) / target).value, (machine.jvm(scala3) / target).value)
        .map(_ / "coverage")
        .filter(_.exists)
      if dataDirs.isEmpty then
        sys.error("no coverage data; run `sbt -Dcoverage=true test coverageReport`")
      val sourceRoot = (ThisBuild / baseDirectory).value
      val coverage = CoverageAggregator
        .aggregate(dataDirs, sourceRoot)
        .getOrElse(sys.error(s"could not aggregate coverage data in $dataDirs"))
      val out = sourceRoot / "target" / "coverage-report"
      IO.createDirectory(out)
      new CoberturaXmlWriter(Seq(sourceRoot), out, None).write(coverage)
      streams.value.log.info(
        f"statement coverage ${coverage.statementCoveragePercent}%.2f%% -> ${out / "cobertura.xml"}"
      )
    }
  )
