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

import zio.json.{DeriveJsonDecoder, JsonDecoder}

/**
 * A module defining classes to represent the data model of the player server
 * related to radio playback. Based on these classes, requests against the
 * server can be executed, and the payload of the responses can be interpreted.
 */
object RadioModel:
  /**
   * A data class representing a radio source.
   *
   * @param id            an internal ID assigned to the radio source
   * @param name          the name of the radio source
   * @param ranking       a ranking
   * @param favoriteIndex an index >= 0 if this source is a favorite; 
   *                      otherwise, the value is less than 0
   * @param favoriteName  the name to use for this source if it is a favorite
   */
  final case class RadioSource(id: String,
                               name: String,
                               ranking: Int,
                               favoriteIndex: Option[Int] = None,
                               favoriteName: Option[String] = None)

  /**
   * A data class representing the list of [[RadioSource]] objects currently
   * available to the radio player.
   *
   * @param sources the list with existing radio sources
   */
  final case class RadioSources(sources: List[RadioSource])

  /**
   * A data class defining messages about updates of the radio playback state.
   * The server sends messages of this type via the _/radio/state-changes_
   * WebSocket connection whenever the playback state changes, and immediately
   * after registration with the current state.
   *
   * @param currentSourceId     the optional ID of the selected radio source
   * @param replacementSourceId the optional ID of the replacement source
   * @param playbackActive      flag whether playback is currently active
   * @param titleInfo           optional information about the currently played
   *                            title
   */
  final case class RadioPlaybackStatusUpdate(currentSourceId: Option[String],
                                             replacementSourceId: Option[String],
                                             playbackActive: Boolean,
                                             titleInfo: Option[String])

  given radioSourceDecoder: JsonDecoder[RadioSource] = DeriveJsonDecoder.gen[RadioSource]
  given radioSourcesDecoder: JsonDecoder[RadioSources] = DeriveJsonDecoder.gen[RadioSources]
  given radioPlaybackStatusUpdateDecoder: JsonDecoder[RadioPlaybackStatusUpdate] =
    DeriveJsonDecoder.gen[RadioPlaybackStatusUpdate]

  /**
   * Constant for an unknown radio source. This constant is used when a radio
   * source ID cannot be resolved.
   */
  final val UnknownRadioSource = RadioSource("0", "Unknown", -1)
