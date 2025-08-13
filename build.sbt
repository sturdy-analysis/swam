ThisBuild / scalaVersion := "2.13.12"

val fs2Version = "2.4.4"

val pureconfigVersion = "0.13.0"

lazy val root = (project in file("."))
  .settings(name := "swam")
  .aggregate(
    swam_core,
    swam_text
//    swam_runtime
  )
  .settings(skip / publish := true)

lazy val swam_core = (project in file("core"))
  .settings(
    name := "swam_core",
    Compile / scalaSource := baseDirectory.value / "src",
    Compile / resourceDirectory := baseDirectory.value / "resources",
    scalacOptions ++= Seq(
      "-feature",
      "-deprecation",
      "-unchecked",
      "-Xno-patmat-analysis",
//      "-Ypatmat-exhaust-depth", "off",
      "-Ymacro-annotations",
      "-Wvalue-discard"
    ),
    addCompilerPlugin("org.typelevel" %% "kind-projector" % "0.13.2" cross CrossVersion.full),
    addCompilerPlugin("com.olegpy" %% "better-monadic-for" % "0.3.1"),
    libraryDependencies ++= Seq(
      "com.beachape" %% "enumeratum" % "1.6.1",
      "co.fs2" %% "fs2-core" % fs2Version,
      "co.fs2" %% "fs2-io" % fs2Version,
      "org.scodec" %% "scodec-stream" % "2.0.0",
      "com.github.pureconfig" %% "pureconfig-generic" % pureconfigVersion,
      "com.github.pureconfig" %% "pureconfig-cats-effect" % pureconfigVersion,
      "org.scodec" %% "scodec-core" % "1.11.7",
      "io.estatico" %% "newtype" % "0.4.4",
      "org.scala-lang.modules" %% "scala-collection-compat" % "2.1.6"
    )
  )

lazy val swam_text = (project in file("text"))
  .dependsOn(swam_core)
  .settings(
    name := "swam_text",
    Compile / scalaSource := baseDirectory.value / "src",
    scalacOptions ++= Seq(
      "-feature",
      "-deprecation",
      "-unchecked",
      "-Xno-patmat-analysis",
      //      "-Ypatmat-exhaust-depth", "off",
      "-Ymacro-annotations",
      "-Wvalue-discard"
    ),
    addCompilerPlugin("org.typelevel" %% "kind-projector" % "0.13.2" cross CrossVersion.full),
    addCompilerPlugin("com.olegpy" %% "better-monadic-for" % "0.3.1"),
    libraryDependencies ++= Seq(
      "com.lihaoyi" %% "fastparse" % "2.3.0",
      "co.fs2" %% "fs2-io" % fs2Version,
    )
  )

//lazy val swam_runtime = (project in file("runtime"))
//  .dependsOn(swam_core % "compile->compile;test->test")
//  .dependsOn(swam_text % "test->test")
//  .settings(
//    name := "swam_runtime",
//    Compile / scalaSource := baseDirectory.value / "src",
//    Compile / resourceDirectory := baseDirectory.value / "resources",
//    Test / scalaSource := baseDirectory.value / "test",
//    Test / resourceDirectory := baseDirectory.value / "test/resources",
//    scalacOptions ++= Seq(
//      "-feature",
//      "-deprecation",
//      "-unchecked",
//      "-Xno-patmat-analysis",
//      //      "-Ypatmat-exhaust-depth", "off",
//      "-Ymacro-annotations",
//      "-Wvalue-discard"
//    ),
//    addCompilerPlugin("org.typelevel" %% "kind-projector" % "0.13.2" cross CrossVersion.full),
//    addCompilerPlugin("com.olegpy" %% "better-monadic-for" % "0.3.1"),
//    libraryDependencies ++= Seq(
//      "com.github.pureconfig" %% "pureconfig-enumeratum" % pureconfigVersion,
//      // test
//      "org.scalatest" %% "scalatest" % "3.2.9" % "test",
//      "com.lihaoyi" %% "pprint" % "0.5.9" % "test"
//    )
//  )
