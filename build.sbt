scalaVersion := "3.9.0"

lazy val root = rootProject
  .settings(
    name := "TaskTracker",
    Compile / exportJars := false,
    libraryDependencies ++= Seq(
      "org.scalatest" %% "scalatest" % "3.2.19" % Test,
      "io.circe" %% "circe-core" % "0.14.14",
      "io.circe" %% "circe-generic" % "0.14.14",
      "io.circe" %% "circe-parser" % "0.14.14"
    )
  )

