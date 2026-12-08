import sbtcrossproject.CrossPlugin.autoImport.CrossType
import sbtcrossproject.CrossPlugin.autoImport.crossProject
import scala.scalanative.build.GC
import scala.scalanative.build.LTO
import scala.scalanative.build.Mode

val scala3Version   = "3.10.1"
val upickleVersion  = "4.4.3"
val tapirVersion    = "1.14.2"
val javaTimeVersion = "2.11.0"
val munitVersion    = "1.3.6"

val muslSysroot = sys.env.get("MUSL_SYSROOT")
val nativeArch  = sys.props("os.arch") match {
  case "amd64" => "x86_64"
  case arch    => arch
}

ThisBuild / scalaVersion := scala3Version

lazy val root = project
  .in(file("."))
  .aggregate(
    shared.jvm,
    shared.native,
    shared.js,
    backend.jvm,
    backend.native,
    frontend
  )
  .settings(
    name           := "clankers-root",
    publish / skip := true
  )

val reStop = taskKey[Unit]("Stop backend JVM background server")
reStop / aggregate := false
reStop             := Def.uncachedTask {
  val service = (backend.jvm / bgJobService).value
  val log     = streams.value.log
  val jobs    = service.jobs
  var count   = 0
  jobs.foreach { job =>
    log.info(s"Stopping background job #${job.id}: ${job.humanReadableName}")
    service.stop(job)
    count += 1
  }
  if (count == 0) {
    log.info("No running background jobs to stop.")
  }
}.value

val reStart = taskKey[Unit]("Start or restart backend JVM server in background with compiled frontend")
reStart / aggregate := false
reStart             := Def.uncachedTask {
  (backend.jvm / Compile / runReload).value
}.value

dist / aggregate := false
dist             := Def.uncachedTask {
  val packaged = (backend.jvm / Universal / packageBin).value
  val linked   = (backend.native / Compile / nativeLink).value
  val zip      = fileConverter.value.toPath(packaged).toFile
  val binary   = fileConverter.value.toPath(linked).toFile
  val base     = (ThisBuild / baseDirectory).value
  val out      = base / "target" / "dist"
  val static   = out / s"clankers-${version.value}-linux-$nativeArch"
  if (muslSysroot.isEmpty) sys.error("dist links the static binary, set MUSL_SYSROOT")
  IO.delete(out)
  IO.copyDirectory(base / "package", out)
  IO.copyFile(zip, out / zip.getName)
  IO.copyFile(binary, static)
  streams.value.log.info(s"Packaged ${out / zip.getName}, $static, and the image files")
  packaged
}.value

addCommandAlias("reStatus", "backendJVM/reloadStatus")
addCommandAlias("reOutput", "backendJVM/reloadOutput")
addCommandAlias("rePause", "backendJVM/reloadPause")
addCommandAlias("reResume", "backendJVM/reloadResume")

lazy val shared = crossProject(JSPlatform, NativePlatform, JVMPlatform)
  .crossType(CrossType.Pure)
  .in(file("shared"))
  .settings(
    name := "clankers-shared",
    scalacOptions += "-Werror",
    Compile / doc / sources := Nil,
    libraryDependencies ++= Seq(
      "com.lihaoyi"                 %% "upickle"         % upickleVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-core"      % tapirVersion,
      "io.github.cquiroz"           %% "scala-java-time" % javaTimeVersion
    )
  )

lazy val backend = crossProject(NativePlatform, JVMPlatform)
  .crossType(CrossType.Pure)
  .in(file("backend"))
  .dependsOn(shared)
  .settings(
    name := "clankers-backend",
    scalacOptions += "-Werror",
    Compile / doc / sources := Nil,
    testFrameworks += new TestFramework("munit.Framework"),
    libraryDependencies ++= Seq(
      "org.typelevel"               %% "cats-effect"          % "3.7.1",
      "co.fs2"                      %% "fs2-core"             % "3.16.0",
      "co.fs2"                      %% "fs2-io"               % "3.16.0",
      "com.outr"                    %% "scribe"               % "3.19.1",
      "com.outr"                    %% "scribe-cats"          % "3.19.1",
      "com.softwaremill.sttp.tapir" %% "tapir-http4s-server"  % tapirVersion,
      "org.http4s"                  %% "http4s-ember-server"  % "0.23.39",
      "com.softwaremill.sttp.tapir" %% "tapir-json-upickle"   % tapirVersion,
      "io.github.cquiroz"           %% "scala-java-time-tzdb" % javaTimeVersion,
      "org.scalameta"               %% "munit"                % munitVersion % Test,
      "org.typelevel"               %% "munit-cats-effect"    % "2.2.1"      % Test
    ),
    Compile / resourceGenerators += Def.task {
      val _         = (frontend / Compile / fullLinkJS).value
      val linked    = (frontend / Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value
      val resources = (frontend / Compile / resourceDirectory).value
      val targetDir = (Compile / resourceManaged).value / "static"
      val sources   = Path.allSubpaths(resources).filter(_._1.isFile).toSeq ++
        IO.listFiles(linked).map(f => f -> f.getName)
      sources.map { (file, name) =>
        val dest = targetDir / name
        IO.copyFile(file, dest)
        dest
      }
    }.taskValue
  )
  .jvmConfigure(_.enablePlugins(JavaAppPackaging))
  .jvmSettings(
    packageName          := "clankers",
    executableScriptName := "clankers",
    maintainer           := "Wei-Chen Lin",
    Universal / mappings += {
      val licence = (ThisBuild / baseDirectory).value / "LICENSE.txt"
      fileConverter.value.toVirtualFile(licence.toPath) -> licence.getName
    }
  )
  .nativeSettings(nativeConfig ~= { config =>
    val embedded = config.withEmbedResources(true)
    muslSysroot.fold(embedded) { sysroot =>
      embedded
        .withTargetTriple(s"$nativeArch-alpine-linux-musl")
        .withCompileOptions(Seq(s"--sysroot=$sysroot", "-Qunused-arguments"))
        .withLinkingOptions(Seq(
          s"--sysroot=$sysroot",
          "-static-pie",
          "-fuse-ld=lld",
          "-Wl,-z,pack-relative-relocs",
          "-s",
          "-lunistring"
        ))
        .withMode(Mode.releaseFast)
        .withLTO(LTO.thin)
        .withGC(GC.boehm)
    }
  })

lazy val frontend = project
  .in(file("frontend"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(shared.js)
  .settings(
    name := "clankers-frontend",
    scalacOptions += "-Werror",
    testFrameworks += new TestFramework("munit.Framework"),
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= {
      _.withModuleKind(ModuleKind.NoModule).withClosureCompiler(true)
    },
    libraryDependencies ++= Seq(
      "com.raquo"     %% "laminar" % "17.2.1",
      "com.lihaoyi"   %% "upickle" % upickleVersion,
      "org.scalameta" %% "munit"   % munitVersion % Test
    )
  )
