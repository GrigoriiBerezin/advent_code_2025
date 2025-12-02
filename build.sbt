lazy val december_01 = project.settings {
  name := "advent_code_2025"
  version := "0.1.0"
  scalaVersion := "3.3.7"
  libraryDependencies ++= Seq(
    "org.typelevel" %% "cats-effect" % "3.5.3"
  )
}


