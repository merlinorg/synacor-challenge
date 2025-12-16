ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / scalaVersion := "3.7.3"

Global / excludeLintKeys += idePackagePrefix

Test / parallelExecution := false

lazy val root = (project in file("."))
  .settings(
    name             := "synacor",
    idePackagePrefix := Some("org.merlin.synacor"),
    libraryDependencies ++= Seq(
      "org.scala-lang.modules" %% "scala-parallel-collections" % "1.2.0",
      "org.scalatest"          %% "scalatest"                  % "3.2.19" % "test",
    ),
    scalacOptions ++= Seq("-deprecation", "-source:future", "-Werror", "-feature", "-new-syntax"),
    javaOptions += "-Xmx16G",
  )
