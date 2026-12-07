ThisBuild / scalaVersion := "3.3.3"

lazy val root = (project in file("."))
  .settings(
    name := "03_state_modeling",
    libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.17" % Test
  )
