organization := "com.github.kmizu"

name := "scomb"

scalaVersion := "3.3.9"

publishMavenStyle := true

libraryDependencies ++= Seq(
  "org.scalatest" %% "scalatest" % "3.2.19" % "test",
  "org.scalacheck" %% "scalacheck" % "1.18.1" % "test"
)

val scaladocBranch = settingKey[String]("branch name for scaladoc -doc-source-url")

scaladocBranch := "main"

Compile / doc/ scalacOptions ++= { Seq(
  "-sourcepath", baseDirectory.value.getAbsolutePath,
  "-doc-source-url", s"github://kmizu/scomb/${scaladocBranch.value}"
)}

Test / testOptions += Tests.Argument("-u", "target/scalatest-reports")

scalacOptions ++= Seq("-unchecked", "-deprecation", "-feature", "-language:implicitConversions")

console / initialCommands += {
  Iterator("com.github.kmizu.scomb._").map(x => "import " + x).mkString("\n")
}

pomExtra := scala.xml.XML.loadString("""<extra>
  <url>https://github.com/kmizu/scomb</url>
  <licenses>
    <license>
      <name>The MIT License</name>
      <url>http://www.opensource.org/licenses/MIT</url>
      <distribution>repo</distribution>
    </license>
  </licenses>
  <scm>
    <url>git@github.com:kmizu/scomb.git</url>
    <connection>scm:git:git@github.com:kmizu/scomb.git</connection>
  </scm>
  <developers>
    <developer>
      <id>kmizu</id>
      <name>Kota Mizushima</name>
      <url>https://github.com/kmizu</url>
    </developer>
  </developers>
</extra>""").child

// Release artifacts are staged locally for sbt 2's Central Portal uploader.
publishTo := localStaging.value
