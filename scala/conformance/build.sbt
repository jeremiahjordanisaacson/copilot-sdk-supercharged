// Real-CLI conformance client for the Scala SDK (see conformance/README.md). The SDK sources of
// this checkout compile together with the client; `writeClasspath` records the runtime classpath
// that client.sh starts the client with, so running it needs no sbt and no network.

val scala3Version = "3.4.2"

lazy val writeClasspath = taskKey[File]("Writes the runtime classpath to target/classpath.txt")

lazy val root = project
  .in(file("."))
  .settings(
    name := "copilot-sdk-scala-conformance",
    scalaVersion := scala3Version,
    Compile / unmanagedSourceDirectories += baseDirectory.value / ".." / "src" / "main" / "scala",
    libraryDependencies ++= Seq(
      "io.circe" %% "circe-core"    % "0.14.9",
      "io.circe" %% "circe-generic" % "0.14.9",
      "io.circe" %% "circe-parser"  % "0.14.9",
    ),
    writeClasspath := {
      val out = target.value / "classpath.txt"
      val entries = (Runtime / fullClasspath).value.files.map(_.getAbsolutePath)
      IO.write(out, entries.mkString(java.io.File.pathSeparator))
      out
    },
  )
