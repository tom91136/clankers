addSbtPlugin("org.portable-scala" % "sbt-scalajs-crossproject"      % "1.4.0")
addSbtPlugin("org.portable-scala" % "sbt-scala-native-crossproject" % "1.4.0")
addSbtPlugin("org.scala-js"       % "sbt-scalajs"                   % "1.23.0")
addSbtPlugin("org.scala-native"   % "sbt-scala-native"              % "0.5.13")
addSbtPlugin("org.scalameta"      % "sbt-scalafmt"                  % "2.6.2")
addSbtPlugin("com.jamesward"      % "sbt-reload"                    % "0.0.8")
addSbtPlugin("com.github.sbt"     % "sbt-native-packager"           % "1.13.0")

// sbt-bonsai is unpublished, so a build without its local snapshot, such as CI, runs without its checks
if ((file(sys.props("user.home")) / ".ivy2/local/net.kurobako/sbt-bonsai_sbt2_3").isDirectory)
  Seq(
    addSbtPlugin("net.kurobako" % "sbt-bonsai" % "0.1.0-SNAPSHOT"),
    // older releases miss the SemanticDB output of sbt 2.1
    addSbtPlugin("ch.epfl.scala" % "sbt-scalafix" % "0.14.10")
  )
else Nil
