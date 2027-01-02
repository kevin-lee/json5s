import sbtcrossproject.CrossProject
import ProjectInfo.*

ThisBuild / scalaVersion := props.ScalaVersion
ThisBuild / crossScalaVersions := props.CrossScalaVersions
ThisBuild / version := props.ProjectVersion
ThisBuild / organization := props.Org
ThisBuild / organizationName := props.OrgName
ThisBuild / developers := List(
  Developer(
    props.GitHubUsername,
    "Kevin Lee",
    "kevin.code@kevinlee.io",
    url(s"https://github.com/${props.GitHubUsername}"),
  )
)
ThisBuild / homepage := url(s"https://github.com/${props.GitHubUsername}/${props.RepoName}").some
ThisBuild / scmInfo :=
  ScmInfo(
    url(s"https://github.com/${props.GitHubUsername}/${props.RepoName}"),
    s"https://github.com/${props.GitHubUsername}/${props.RepoName}.git",
  ).some

lazy val checkCoreDependencies = taskKey[Unit](
  "Check that `core` needs only the Scala standard library and the platform libraries at run time"
)

lazy val root = (project in file("."))
  .settings(
    name := props.ProjectName
  )
  .settings(noPublish)
  .aggregate(
    coreJvm,
    coreJs,
    coreNative,
    conformanceJvm,
    conformanceJs,
    conformanceNative,
    benchJvm,
    benchJs,
  )

lazy val core = module("core", crossProject(JVMPlatform, JSPlatform, NativePlatform))
  .settings(
    checkCoreDependencies := {
      val unwanted = unwantedDependencies(allDependencies.value)
      if (unwanted.nonEmpty)
        sys.error(s"${name.value} must have no library at run time, but it has: ${unwanted.mkString(", ")}")
    }
  )

lazy val coreJvm    = core.jvm
lazy val coreJs     = core.js.settings(jsSettingsForFuture)
lazy val coreNative = core.native.settings(nativeSettings)

lazy val conformance = module("conformance", crossProject(JVMPlatform, JSPlatform, NativePlatform))
  .dependsOn(core % "test->test")
  .settings(noPublish)
  .settings(
    Compile / sourceGenerators += Def.task {
      CorporaGenerator.generate(
        (ThisBuild / baseDirectory).value / "modules" / "conformance" / "corpora",
        (Compile / sourceManaged).value,
      )
    }.taskValue
  )

lazy val conformanceJvm    = conformance.jvm
lazy val conformanceJs     = conformance.js.settings(jsSettingsForFuture)
lazy val conformanceNative = conformance.native.settings(nativeSettings)

lazy val bench = module("bench", crossProject(JVMPlatform, JSPlatform))
  .dependsOn(core)
  .settings(noPublish)
  .settings(baselineSettings)
  .jvmConfigure(_.enablePlugins(JmhPlugin))
  .jvmSettings(benchSettings(Def.setting((ThisBuild / baseDirectory).value / "modules" / "bench" / "local")))
  .jsSettings(scalaJSUseMainModuleInitializer := true)

lazy val benchJvm = bench.jvm
lazy val benchJs  = bench.js.settings(jsSettingsForFuture)
