lazy val tip = project.in(file("tip")).settings(
  target := baseDirectory.value.getParentFile / "build" / "tip"
)

lazy val homework = project.in(file(".")).dependsOn(tip).settings(
  scalaVersion := (tip / scalaVersion).value,
  sourcesInBase := false,
  Compile / scalaSource := baseDirectory.value / "solutions",
  Compile / unmanagedSources += baseDirectory.value / "Main.scala",
  Compile / run / mainClass := Some("homework.Main"),
  Test / scalaSource := baseDirectory.value / "tests",
  Test / test := (Test / runMain).toTask(" HomeworkTests").value
)
