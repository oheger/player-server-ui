/*
 * Copyright 2023-2026 Oliver Heger.
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

import sbt.*
import sbt.Keys.*
import org.scalajs.linker.interface.{ModuleKind, ModuleSplitStyle}
import org.scalajs.jsenv.nodejs.NodeJSEnv
import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport.*

lazy val VersionLaminar = "17.2.1"
lazy val VersionScala = "3.3.9"
lazy val VersionScalaJsDom = "2.8.1"
lazy val VersionSttp = "3.11.0"

lazy val VersionJqueryFacade = "2.1"
lazy val VersionScalaTest = "3.2.20"

lazy val playerServerUi = project.in(file("."))
  .enablePlugins(ScalaJSPlugin)
  .settings(
    scalaVersion := VersionScala,
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= {
      _.withModuleKind(ModuleKind.ESModule)
        .withModuleSplitStyle(ModuleSplitStyle.FewestModules)
    },
    libraryDependencies ++= Seq(
      "org.scala-js" % "scalajs-dom_sjs1_3" % VersionScalaJsDom,
      "com.raquo" % "laminar_sjs1_3" % VersionLaminar,
      "com.softwaremill.sttp.client3" % "core_sjs1_3" % VersionSttp,
      "com.softwaremill.sttp.client3" % "zio-json_sjs1_3" % VersionSttp,
      "org.scalatest" % "scalatest_sjs1_3" % VersionScalaTest % Test,
      "org.querki" % "jquery-facade_sjs1_3" % VersionJqueryFacade % Test,
    ),

    Test / scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.CommonJSModule) },
    Test / jsEnv := Def.uncached {
      val setup = (baseDirectory.value / "test-jsdom-setup.cjs").getAbsolutePath
      new NodeJSEnv(NodeJSEnv.Config().withArgs(List("--require", setup)))
    }
  )
