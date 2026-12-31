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

package com.github.oheger.playerserverui

import com.github.oheger.playerserverui.model.RadioModel
import com.github.oheger.playerserverui.service.RadioService
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.util.{Failure, Success, Try}

/**
 * A class storing the state of the player server UI.
 *
 * @param radioService the service to interact with the radio player
 */
class DefaultUIModel(radioService: RadioService) extends UIModel:
  /** Stores the current list of radio sources. */
  private val radioSourcesVar: Var[Option[Try[List[RadioModel.RadioSource]]]] = Var(None)

  /**
   * Stores the latest playback state update received from the server. The value
   * is _None_ until the first update arrives, and can hold a _Failure_ if a
   * server request or the WebSocket connection failed.
   */
  private val radioPlaybackStateVar: Var[Option[Try[RadioModel.RadioPlaybackStatusUpdate]]] = Var(None)

  /** A Var for storing the flag to display the radio source selection. */
  private val showRadioSourceSelectionVar = Var(false)

  /** A var for storing the sort mode for radio sources. */
  private val radioSourcesSortModeVar = Var(UIModel.RadioSourcesSortMode.Ranking)

  /** Signal for the current list of radio sources. */
  override val radioSourcesSignal: Signal[Option[Try[List[RadioModel.RadioSource]]]] = radioSourcesVar.signal

  /**
   * A signal used for internal purposes that generates a map from the list of
   * current radio sources using the source IDs as keys. This can be used to
   * obtain the radio source from an ID.
   */
  private val radioSourcesMapSignal = radioSourcesSignal.map:
    case Some(Success(sources)) =>
      sources.map(source => source.id -> source).toMap
    case _ => Map.empty

  override val radioPlaybackStateSignal: Signal[Option[Try[UIModel.RadioPlaybackState]]] =
    radioPlaybackStateVar.signal.combineWith(radioSourcesMapSignal).map: (optState, sourceMap) =>
      optState.map(_.map(state => toRadioPlaybackState(state, sourceMap)))

  /**
   * A flag to record whether the listener for playback state updates has
   * already been registered. This is used to ensure that the listener is only
   * registered once.
   */
  private var radioStateListenerRegistered = false

  override def showRadioSourceSelectionSignal: Signal[Boolean] = showRadioSourceSelectionVar.signal

  override def radioSourcesSortModeSignal: Signal[UIModel.RadioSourcesSortMode] = radioSourcesSortModeVar.signal

  /**
   * Loads the current list of radio sources from the server using the
   * [[RadioService]].
   */
  override def initRadioSources(): Unit =
    radioService.loadRadioSources().onComplete: triedSources =>
      radioSourcesVar.set(Some(triedSources.map(_.sources)))

  override def initRadioPlaybackState(): Unit =
    if !radioStateListenerRegistered then
      radioStateListenerRegistered = true
      registerRadioStateListener()

  override def startRadioPlayback(): Unit =
    handleCommandResult(radioService.startPlayback())

  override def stopRadioPlayback(): Unit =
    handleCommandResult(radioService.stopPlayback())

  override def changeRadioSource(sourceID: String): Unit =
    showRadioSourceSelection(visible = false)
    handleCommandResult(radioService.changeCurrentSource(sourceID))

  override def showRadioSourceSelection(visible: Boolean): Unit =
    showRadioSourceSelectionVar set visible

  override def setRadioSourcesSortMode(mode: UIModel.RadioSourcesSortMode): Unit =
    radioSourcesSortModeVar set mode

  override def shutdown(): Unit =
    radioPlaybackStateVar set Some(Failure(new IllegalStateException("Server is no longer available.")))
    radioService.shutdown()

  /**
   * Handles the result of a command sent to the server. On success, the
   * corresponding state update is delivered via the WebSocket connection, so
   * no local state reconstruction is needed. A failure is recorded in the
   * playback state signal.
   *
   * @param result the future with the outcome of the command
   */
  private def handleCommandResult(result: Future[Unit]): Unit =
    result.onComplete:
      case Failure(exception) => radioPlaybackStateVar set Some(Failure(exception))
      case Success(_) => ()

  /**
   * Registers the listener for playback state updates. The registration yields
   * a [[Future]] that completes when the underlying WebSocket connection is no
   * longer available. This function registers a completion function that
   * evaluates the result the connection future was completed with.
   */
  private def registerRadioStateListener(): Unit =
    val futRegistration = radioService.registerStateUpdateListener(handlePlaybackStateUpdate)
    futRegistration onComplete radioStateConnectionCompleted

  /**
   * The function to handle [[RadioModel.RadioPlaybackStatusUpdate]] messages
   * received from the server. The playback state signal is updated directly
   * from the information contained in the message.
   *
   * @param update the playback state update from the server
   */
  private def handlePlaybackStateUpdate(update: RadioModel.RadioPlaybackStatusUpdate): Unit =
    radioPlaybackStateVar.set(Some(Success(update)))

  /**
   * A function that is called when the WebSocket connection for playback state
   * updates is closed.
   *
   * @param result the value of the completed future
   */
  private def radioStateConnectionCompleted(result: Try[Unit]): Unit =
    result match
      case Failure(exception) =>
        radioPlaybackStateVar.set(Some(Failure(exception)))
      case _ =>
        println("Radio playback state connection closed. Trying to reestablish it.")
        registerRadioStateListener()

  /**
   * Converts a playback state update from the server to the [[UIModel.RadioPlaybackState]]
   * displayed by the UI, resolving the contained source IDs to radio sources.
   *
   * @param state     the playback state update
   * @param sourceMap the map of available radio sources by ID
   * @return the corresponding UI playback state
   */
  private def toRadioPlaybackState(state: RadioModel.RadioPlaybackStatusUpdate,
                                   sourceMap: Map[String, RadioModel.RadioSource]): UIModel.RadioPlaybackState =
    UIModel.RadioPlaybackState(
      currentSource = state.currentSourceId.map(resolveRadioSource(_, sourceMap)),
      replacementSource = state.replacementSourceId.map(resolveRadioSource(_, sourceMap)),
      playbackEnabled = state.playbackActive,
      titleInfo = state.titleInfo.getOrElse("")
    )

  /**
   * Resolves the ID of a radio source to the corresponding [[RadioModel.RadioSource]].
   * If the ID cannot be resolved, a dummy radio source is returned.
   *
   * @param id        the radio source ID
   * @param sourceMap the map of available radio sources by ID
   * @return the resolved radio source
   */
  private def resolveRadioSource(id: String,
                                 sourceMap: Map[String, RadioModel.RadioSource]): RadioModel.RadioSource =
    sourceMap.getOrElse(id, RadioModel.UnknownRadioSource)
