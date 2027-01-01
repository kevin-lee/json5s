import sbt.*
import sbt.Keys.*
import org.portablescala.sbtplatformdeps.PlatformDepsPlugin.autoImport.*
import sbtcrossproject.CrossProject
import scalafix.sbt.ScalafixPlugin.autoImport.*
import scoverage.ScoverageKeys.*
import wartremover.WartRemover.autoImport.*
import devoops.DevOopsGitHubPlugin.autoImport.findRepoOrgAndName

import java.util.regex.Pattern

/** @author Kevin Lee
  */
object ProjectInfo {

  object props {
    val Scala2Version = "2.13.18"
    val Scala3Version = "3.3.8"

    val ScalaVersion       = Scala3Version
    val CrossScalaVersions = List(Scala2Version, Scala3Version)

    /** The lowest Java version that can run the published class files. */
    val JavaVersion = "17"

    val Org     = "io.kevinlee"
    val OrgName = ""

    private val gitHubRepo = findRepoOrgAndName

    val GitHubUsername = gitHubRepo.fold("kevin-lee")(_.orgToString)
    val RepoName       = gitHubRepo.fold("json5s")(_.nameToString)

    val ProjectName = "json5s"

    val ProjectVersion = "0.1.0-SNAPSHOT"

    val licenses = List(License.MIT)

    val HedgehogVersion = "0.15.0"

    val IncludeTest: String = "compile->compile;test->test"
  }

  object libs {

    object tests {
      lazy val hedgehog = Def.setting(
        List(
          "qa.hedgehog" %%% "hedgehog-core"   % props.HedgehogVersion % Test,
          "qa.hedgehog" %%% "hedgehog-runner" % props.HedgehogVersion % Test,
          "qa.hedgehog" %%% "hedgehog-sbt"    % props.HedgehogVersion % Test,
        )
      )
    }

  }

  def isScala3(scalaVersion: String): Boolean = scalaVersion.startsWith("3.")

  /** The libraries that a user of `core` gets, except the Scala standard library and the platform libraries. */
  def unwantedDependencies(dependencies: Seq[ModuleID]): Seq[ModuleID] =
    dependencies.filterNot(module => isTestOrTool(module) || isStandardOrPlatform(module))

  /** sbt adds the compiler, the documentation tool and the compiler plugins, but users do not get them. */
  private def isTestOrTool(module: ModuleID): Boolean =
    module
      .configurations
      .exists(config => Set("test", "plugin", "scala-tool", "scala-doc-tool").contains(config.split("->").head))

  private def isStandardOrPlatform(module: ModuleID): Boolean =
    module.organization match {
      case "org.scala-lang" => List("scala-library", "scala3-library").exists(module.name.startsWith)
      case "org.scala-js" | "org.scala-native" => true
      case _ => false
    }

  /** WartRemover and Scalafix skip all files below these folders, because WartRemover cannot turn off single rules for a
    * file. The code in `json5s/internal` needs that: its speed depends on `var`, `while`, `null`, `return` and `throw`.
    */
  lazy val foldersWithoutLintRules = settingKey[Seq[File]]("The folders that WartRemover and Scalafix skip")

  private def sourcesWithoutLintRules(config: Configuration): Def.Initialize[Task[Seq[File]]] = Def.task {
    val folders = foldersWithoutLintRules.value
    (config / unmanagedSources)
      .value
      .filter(file => folders.exists(folder => file.toPath.startsWith(folder.toPath)))
  }

  private def strictSources(config: Configuration): Def.Initialize[Task[Seq[File]]] = Def.task {
    (config / unmanagedSources).value.diff(sourcesWithoutLintRules(config).value)
  }

  /** The frozen prototypes do not follow the lint rules. */
  lazy val baselineSettings: SettingsDefinition =
    foldersWithoutLintRules ++= (Compile / unmanagedSourceDirectories).value.map(_ / "json5s" / "bench" / "baseline")

  /** `localFolder` can hold more candidates for the benchmarks. Git ignores it, and it does not have to exist. */
  def benchSettings(localFolder: Def.Initialize[File]): SettingsDefinition = List(
    foldersWithoutLintRules += localFolder.value,
    Compile / unmanagedSourceDirectories += localFolder.value / "src",
    scalacOptions += s"-Wconf:src=${Pattern.quote(localFolder.value.getPath)}/.*:s",
    libraryDependencies ++= LocalCandidates.libraries(localFolder.value / "libraries.txt"),
  )

  // format: off
  def prefixedProjectName(name: String) = s"${props.RepoName}${if (name.isEmpty) "" else s"-$name"}"
  // format: on

  ////

  def module(projectName: String, crossProject: CrossProject.Builder): CrossProject = {
    val names          = projectName.split("/")
    val theProjectName = names.last
    val location       = names.toList
    val prefixedName   = prefixedProjectName(theProjectName)
    commonModule(prefixedName, location, crossProject)
  }

  def testModule(projectName: String, crossProject: CrossProject.Builder): CrossProject = {

    val names          = projectName.split("/")
    val theProjectName = names.last

    val prefixedName = s"test-${prefixedProjectName(theProjectName)}"
    val location     = (names.init :+ prefixedName).toList

    commonModule(prefixedName, location, crossProject)
  }

  def commonModule(prefixedName: String, path: List[String], crossProject: CrossProject.Builder): CrossProject = {
    val modulePath = file(("modules" :: path).mkString("/"))
    List(
      modulePath / "shared" / "src" / "main" / "scala",
      modulePath / "shared" / "src" / "test" / "scala",
    ).foreach(IO.createDirectory)
    crossProject
      .in(modulePath)
      .settings(
        name := prefixedName,
        fork := true,
        semanticdbEnabled := true,
        scalafixConfig := (
          if (scalaVersion.value.startsWith("3"))
            ((ThisBuild / baseDirectory).value / ".scalafix-scala3.conf").some
          else
            ((ThisBuild / baseDirectory).value / ".scalafix-scala2.conf").some
        ),
        // As in Scala 3, `apply` and `copy` of a case class are private when its constructor is private.
        scalacOptions ++= (if (isScala3(scalaVersion.value)) List("-no-indent", "-explain")
                           else List("-Xsource:3", "-Xsource-features:case-apply-copy-access")),
        scalacOptions ++= List("-release", props.JavaVersion),
        javacOptions ++= List("--release", props.JavaVersion),
        //      scalacOptions ~= (ops => ops.filter(_ != "UTF-8")),
        libraryDependencies ++= libs.tests.hedgehog.value,
        wartremoverErrors ++= Warts.allBut(Wart.Any, Wart.Nothing, Wart.ImplicitConversion, Wart.ImplicitParameter),
        foldersWithoutLintRules := ((Compile / unmanagedSourceDirectories).value ++ (Test / unmanagedSourceDirectories).value)
          .map(_ / "json5s" / "internal"),
        wartremoverExcluded ++= sourcesWithoutLintRules(Compile).value ++ sourcesWithoutLintRules(Test).value,
        Compile / scalafix / unmanagedSources := strictSources(Compile).value,
        Test / scalafix / unmanagedSources := strictSources(Test).value,
        Compile / console / scalacOptions :=
          (console / scalacOptions)
            .value
            .filterNot(option => option.contains("wartremover") || option.contains("import")),
        Test / console / scalacOptions :=
          (console / scalacOptions)
            .value
            .filterNot(option => option.contains("wartremover") || option.contains("import")),
        /* } WartRemover and scalacOptions */
        licenses := props.licenses,
        /* coverage { */
        coverageHighlighting := (CrossVersion.partialVersion(scalaVersion.value) match {
          case Some((2, 10)) | Some((2, 11)) =>
            false
          case _ =>
            true
        }),
        /* } coverage */

        //      scalacOptions ~= (_.filterNot(_.startsWith("-language"))),
        //      scalacOptions ++= List(
        //        "-language:dynamics",
        //        "-language:existentials",
        //        "-language:higherKinds",
        //        "-language:reflectiveCalls",
        //        "-language:experimental.macros",
        //        "-language:implicitConversions",
        //      ),
      )
  }

  lazy val jsSettingsForFuture: SettingsDefinition = List(
    Test / fork := false,
    Test / scalacOptions ++= (if (scalaVersion.value.startsWith("3")) List.empty
                              else List("-P:scalajs:nowarnGlobalExecutionContext")),
    Test / compile / scalacOptions ++= (if (scalaVersion.value.startsWith("3")) List.empty
                                        else List("-P:scalajs:nowarnGlobalExecutionContext")),
    coverageEnabled := false,
  )

  lazy val nativeSettings: SettingsDefinition = List(
    Test / fork := false,
    coverageEnabled := false,
  )

}
