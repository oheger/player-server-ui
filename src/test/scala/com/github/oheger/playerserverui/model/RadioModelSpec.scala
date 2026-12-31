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

package com.github.oheger.playerserverui.model

import org.scalatest.EitherValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import zio.json.*

/**
  * Test class for some of the functionality provided by [[RadioModel]].
  */
class RadioModelSpec extends AnyFlatSpec, Matchers, EitherValues:
  "RadioPlaybackStatusUpdate" should "decode a JSON object with all properties set" in :
    val json =
      """
        |{
        |  "currentSourceId": "source1",
        |  "replacementSourceId": "source2",
        |  "playbackActive": true,
        |  "titleInfo": "some title"
        |}""".stripMargin

    json.fromJson[RadioModel.RadioPlaybackStatusUpdate] should be(Right(
      RadioModel.RadioPlaybackStatusUpdate(Some("source1"), Some("source2"), playbackActive = true,
        Some("some title"))
    ))

  it should "decode null values for optional properties as None" in :
    val json =
      """
        |{
        |  "currentSourceId": null,
        |  "replacementSourceId": null,
        |  "playbackActive": false,
        |  "titleInfo": null
        |}""".stripMargin

    json.fromJson[RadioModel.RadioPlaybackStatusUpdate] should be(Right(
      RadioModel.RadioPlaybackStatusUpdate(None, None, playbackActive = false, None)
    ))

  it should "fail to decode JSON without the playbackActive property" in :
    val json =
      """
        |{
        |  "currentSourceId": "source1",
        |  "replacementSourceId": null,
        |  "titleInfo": null
        |}""".stripMargin

    json.fromJson[RadioModel.RadioPlaybackStatusUpdate].isLeft shouldBe true
