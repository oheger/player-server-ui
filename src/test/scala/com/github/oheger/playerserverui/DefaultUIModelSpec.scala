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

import com.github.oheger.playerserverui.UIModel.RadioSourcesSortMode.Alphabetic
import com.github.oheger.playerserverui.model.RadioModel
import com.github.oheger.playerserverui.service.RadioService
import com.raquo.airstream.core.{EventStream, Observer, Signal}
import com.raquo.airstream.ownership.ManualOwner
import com.raquo.airstream.state.{StrictSignal, Var}
import org.scalatest.compatible.Assertion
import org.scalatest.flatspec.AsyncFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.util.{Failure, Success, Try}

object DefaultUIModelSpec:
  /** Timeout when waiting for a specific signal value. */
  private val SignalTimeoutMs = 3000

  /**
    * The URL to be used when initializing a radio service. Since the service is
    * not actually invoked, this is a dummy URL.
    */
  private val ServiceUrl = "https://radio.example.org"

  /**
    * Returns the radio sources with the given IDs from the [[DummyUIModel]] in
    * the specified order.
    *
    * @param ids the IDs of the desired radio sources
    * @return the ordered list with these radio sources
    */
  private def radioSourcesByID(ids: String*): List[RadioModel.RadioSource] =
    ids.map: id =>
      DummyUIModel.DummyRadioSources.sources.find(_.id == id).get
    .toList
end DefaultUIModelSpec

/**
  * Test class for [[DefaultUIModel]].
  */
class DefaultUIModelSpec extends AsyncFlatSpec, Matchers:
  /**
    * The execution context for asynchronous checks of ScalaTest. This must be
    * the context used by Scala.js.
    */
  implicit override def executionContext: ExecutionContext =
    scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

  import DefaultUIModelSpec.*

  /**
    * Helper function for checking whether a signal takes a specific value. The
    * function checks asynchronously whether a value as specified by a condition
    * is found within a timeout. Otherwise, a failed assertion is returned that
    * contains the list of values seen from the signal.
    *
    * @param signal the signal to test
    * @param test   the function to check the signal value
    * @tparam A the type of the signal
    * @return a ''Future'' with an assertion to check asynchronously
    */
  private def assertSignal[A](signal: Signal[A])(test: A => Boolean): Future[Assertion] =
    val promise = Promise[Boolean]()
    implicit val owner: ManualOwner = new ManualOwner
    // Test the current value first. It will not occur in the changes stream.
    if test(signal.observe.now()) then
      Future:
        true shouldBe true
    else
      val seenValuesVar: Var[List[A]] = Var(Nil)
      val signalChanges = signal.changes
        .filter: value =>
          seenValuesVar.update(value :: _)
          test(value)
        .map(_ => true)
      val timeout = EventStream.delay(SignalTimeoutMs, false, emitOnce = true)
      val observer = Observer[Boolean](f => promise.trySuccess(f))
      signalChanges.addObserver(observer)
      timeout.addObserver(observer)
      promise.future.map: result =>
        if result then true shouldBe true
        else seenValuesVar.signal.observe.now() should be(List("*"))
      .andThen { _ => owner.killSubscriptions() }

  /**
    * Helper function for checking a signal against a specific value. This
    * function is analogous to ''assertSignal()'', but instead of a check
    * function, an expected value can be specified directly.
    *
    * @param signal        the signal to test
    * @param expectedValue the expected value of this signal
    * @tparam A the type of the signal
    * @return a ''Future'' with an assertion that checks the signal value
    */
  private def assertSignalValue[A](signal: Signal[A], expectedValue: A): Future[Assertion] =
    assertSignal(signal)(_ == expectedValue)

  /**
    * Creates a new instance of [[DefaultUIModel]] with the specified radio
    * service and calls the ''init'' functions for the radio sources and the
    * radio playback state.
    *
    * @param service the radio service to use
    * @return the initialized model object
    */
  private def createInitializedModel(service: RadioService = new RadioServiceTestImpl): DefaultUIModel =
    val model = new DefaultUIModel(service)
    model.initRadioSources()
    model.initRadioPlaybackState()
    model

  /**
    * Runs a test for playback state update processing. A test model is created,
    * and the state update listener is registered asynchronously. When this is
    * done, the given test function is invoked with the model and the test radio
    * service.
    *
    * @param test the function that runs the test
    * @return the assertion returned by the test function
    */
  private def stateUpdateListenerTest(test: (DefaultUIModel, RadioServiceTestImpl) => Future[Assertion],
                                     service: RadioServiceTestImpl = new RadioServiceTestImpl):
  Future[Assertion] =
    val model = createInitializedModel(service)

    for
      _ <- assertSignalValue(model.radioPlaybackStateSignal, Some(Success(DummyUIModel.TestRadioPlaybackState)))
      _ <- assertSignalValue(service.listenerRegistrationSignal, 1)
      result <- test(model, service)
    yield result

  "initRadioSources" should "fetch the radio sources from the server" in :
    val RadioSourcesList = List(
      RadioModel.RadioSource("s1", "RadioSource1", 1),
      RadioModel.RadioSource("s2", "RadioSource2", 2),
      RadioModel.RadioSource("s3", "RadioSource3", 3),
    )
    val service = new RadioService(ServiceUrl):
      override def loadRadioSources(): Future[RadioModel.RadioSources] =
        Future.successful(RadioModel.RadioSources(RadioSourcesList))

    val model = new DefaultUIModel(service)
    model.initRadioSources()

    assertSignalValue(model.radioSourcesSignal, Some(Success(RadioSourcesList)))

  it should "record an exception when loading the radio sources from the server" in :
    val exception = new IllegalStateException("Test exception when loading radio sources.")
    val service = new RadioService(ServiceUrl):
      override def loadRadioSources(): Future[RadioModel.RadioSources] =
        Future.failed(exception)

    val model = new DefaultUIModel(service)
    model.initRadioSources()

    assertSignalValue(model.radioSourcesSignal, Some(Failure(exception)))

  it should "initially have a value of None" in :
    val model = new DefaultUIModel(new RadioService(ServiceUrl))

    assertSignalValue(model.radioSourcesSignal, None)

  "initRadioPlaybackState" should "initialize the playback state from a state update" in :
    val model = createInitializedModel()

    assertSignalValue(model.radioPlaybackStateSignal, Some(Success(DummyUIModel.TestRadioPlaybackState)))

  it should "also initialize a replacement source if it is defined" in :
    val replacementSource = DummyUIModel.DummyRadioSources.sources.head
    val expectedPlaybackState = DummyUIModel.TestRadioPlaybackState.copy(replacementSource = Some(replacementSource))
    val service = new RadioServiceTestImpl(
      initState = DummyUIModel.TestPlaybackStatusUpdate.copy(replacementSourceId = Some(replacementSource.id))
    )

    val model = createInitializedModel(service)

    assertSignalValue(model.radioPlaybackStateSignal, Some(Success(expectedPlaybackState)))

  it should "also initialize the title information if it is defined" in :
    val CurrentTitle = "Marillion / Cinderella Search"
    val expectedPlaybackState = DummyUIModel.TestRadioPlaybackState.copy(titleInfo = CurrentTitle)
    val service = new RadioServiceTestImpl(
      initState = DummyUIModel.TestPlaybackStatusUpdate.copy(titleInfo = Some(CurrentTitle))
    )

    val model = createInitializedModel(service)

    assertSignalValue(model.radioPlaybackStateSignal, Some(Success(expectedPlaybackState)))

  it should "report an unknown radio source if the current source ID cannot be resolved" in :
    val service = new RadioServiceTestImpl(
      initState = DummyUIModel.TestPlaybackStatusUpdate.copy(currentSourceId = Some("unknownID"))
    )
    val expectedState = DummyUIModel.TestRadioPlaybackState.copy(currentSource = Some(RadioModel.UnknownRadioSource))

    val model = createInitializedModel(service)

    assertSignalValue(model.radioPlaybackStateSignal, Some(Success(expectedState)))

  it should "report no current source if the current source ID is undefined" in :
    val service = new RadioServiceTestImpl(
      initState = DummyUIModel.TestPlaybackStatusUpdate.copy(currentSourceId = None)
    )
    val expectedState = DummyUIModel.TestRadioPlaybackState.copy(currentSource = None)

    val model = createInitializedModel(service)

    assertSignalValue(model.radioPlaybackStateSignal, Some(Success(expectedState)))

  it should "record an exception when registering a state update listener" in :
    val exception = new IllegalStateException("Test exception when registering a radio state update listener.")

    stateUpdateListenerTest: (model, service) =>
      service.completeRadioMessageConnection(Failure(exception))

      assertSignalValue(model.radioPlaybackStateSignal, Some(Failure(exception)))

  it should "initially have a value of None" in :
    val model = new DefaultUIModel(new RadioService(ServiceUrl))

    assertSignalValue(model.radioPlaybackStateSignal, None)

  "startRadioPlayback" should "update the playback state from the resulting state update" in :
    val initialRadioState = DummyUIModel.TestRadioPlaybackState.copy(playbackEnabled = false)
    val service = new RadioServiceTestImpl(
      initState = DummyUIModel.TestPlaybackStatusUpdate.copy(playbackActive = false)
    )

    val model = createInitializedModel(service)

    assertSignalValue(model.radioPlaybackStateSignal, Some(Success(initialRadioState))) flatMap : _ =>
      model.startRadioPlayback()
      assertSignalValue(model.radioPlaybackStateSignal, Some(Success(DummyUIModel.TestRadioPlaybackState)))

  it should "handle a failed update" in :
    val exception = new IllegalStateException("Test exception when starting playback.")
    val service = new RadioServiceTestImpl:
      override def startPlayback(): Future[Unit] =
        Future.failed(exception)

    val model = new DefaultUIModel(service)
    model.initRadioPlaybackState()
    model.startRadioPlayback()

    assertSignalValue(model.radioPlaybackStateSignal, Some(Failure(exception)))

  "stopRadioPlayback" should "update the playback state from the resulting state update" in :
    val expCurrentSource = DummyUIModel.TestRadioPlaybackState.copy(playbackEnabled = false)

    val model = createInitializedModel()

    assertSignalValue(model.radioPlaybackStateSignal,
      Some(Success(DummyUIModel.TestRadioPlaybackState))) flatMap : _ =>
      model.stopRadioPlayback()
      assertSignalValue(model.radioPlaybackStateSignal, Some(Success(expCurrentSource)))

  it should "handle a failed update" in :
    val exception = new IllegalStateException("Test exception when stopping playback.")
    val service = new RadioServiceTestImpl:
      override def stopPlayback(): Future[Unit] =
        Future.failed(exception)

    val model = new DefaultUIModel(service)
    model.initRadioPlaybackState()
    model.stopRadioPlayback()

    assertSignalValue(model.radioPlaybackStateSignal, Some(Failure(exception)))

  "changeRadioSource" should "change the current radio source successfully" in :
    val newSourceID = "theNewCurrentRadioSource"
    val newSourceVar: Var[String] = Var("")

    val service = new RadioService(ServiceUrl):
      override def changeCurrentSource(id: String): Future[Unit] =
        newSourceVar set id
        Future.successful(())

    val model = new DefaultUIModel(service)
    model.changeRadioSource(newSourceID)

    assertSignalValue(newSourceVar.signal, newSourceID)

  it should "handle a failed change of the current radio source" in :
    val exception = new IllegalStateException("Test exception when changing the radio source.")
    val service = new RadioServiceTestImpl:
      override def changeCurrentSource(id: String): Future[Unit] =
        Future.failed(exception)

    val model = createInitializedModel(service)
    model.changeRadioSource("someSourceID")

    assertSignalValue(model.radioPlaybackStateSignal, Some(Failure(exception)))

  "shutdown" should "shutdown the player server" in :
    var shutdownCalls = 0
    val service = new RadioService(ServiceUrl):
      override def shutdown(): Unit =
        shutdownCalls += 1

    val model = new DefaultUIModel(service)
    model.shutdown()

    shutdownCalls should be(1)

  it should "update the radio playback state" in :
    val service = new RadioService(ServiceUrl):
      override def shutdown(): Unit = ()

    val model = createInitializedModel(service)
    model.shutdown()

    assertSignal(model.radioPlaybackStateSignal):
      case Some(Failure(exception)) if exception.isInstanceOf[IllegalStateException] => true
      case _ => false

  "The state update listener" should "be registered only once" in :
    stateUpdateListenerTest: (model, service) =>
      model.initRadioPlaybackState()

      assertSignalValue(service.listenerRegistrationSignal, 1) flatMap : _ =>
        val newSource = DummyUIModel.DummyRadioSources.sources(1)
        val expectedState = DummyUIModel.TestRadioPlaybackState.copy(currentSource = Some(newSource))
        service.sendStateUpdate(DummyUIModel.TestPlaybackStatusUpdate.copy(currentSourceId = Some(newSource.id)))

        assertSignalValue(model.radioPlaybackStateSignal, Some(Success(expectedState)))

  it should "be registered anew if the connection is closed in a normal way" in :
    stateUpdateListenerTest: (_, service) =>
      service.completeRadioMessageConnection()

      assertSignalValue(service.listenerRegistrationSignal, 2)

  it should "update the current source" in :
    stateUpdateListenerTest: (model, service) =>
      val newSource = DummyUIModel.DummyRadioSources.sources(1)
      val expectedState = DummyUIModel.TestRadioPlaybackState.copy(currentSource = Some(newSource))

      service.sendStateUpdate(DummyUIModel.TestPlaybackStatusUpdate.copy(currentSourceId = Some(newSource.id)))

      assertSignalValue(model.radioPlaybackStateSignal, Some(Success(expectedState)))

  it should "update the replacement source" in :
    stateUpdateListenerTest: (model, service) =>
      val replacementSource = DummyUIModel.DummyRadioSources.sources(2)
      val expectedState1 = DummyUIModel.TestRadioPlaybackState.copy(replacementSource = Some(replacementSource))

      service.sendStateUpdate(
        DummyUIModel.TestPlaybackStatusUpdate.copy(replacementSourceId = Some(replacementSource.id))
      )
      assertSignalValue(model.radioPlaybackStateSignal, Some(Success(expectedState1))) flatMap : _ =>
        service.sendStateUpdate(DummyUIModel.TestPlaybackStatusUpdate.copy(replacementSourceId = None))
        assertSignalValue(model.radioPlaybackStateSignal, Some(Success(DummyUIModel.TestRadioPlaybackState)))

  it should "update the title information" in :
    val CurrentTitleInfo = "Dire Straits / Brothers in Arms"
    stateUpdateListenerTest: (model, service) =>
      val expectedState = DummyUIModel.TestRadioPlaybackState.copy(titleInfo = CurrentTitleInfo)

      service.sendStateUpdate(DummyUIModel.TestPlaybackStatusUpdate.copy(titleInfo = Some(CurrentTitleInfo)))

      assertSignalValue(model.radioPlaybackStateSignal, Some(Success(expectedState))) flatMap : _ =>
        service.sendStateUpdate(DummyUIModel.TestPlaybackStatusUpdate.copy(titleInfo = None))
        assertSignalValue(model.radioPlaybackStateSignal, Some(Success(DummyUIModel.TestRadioPlaybackState)))

  it should "update the playback active flag" in :
    stateUpdateListenerTest: (model, service) =>
      val expectedState = DummyUIModel.TestRadioPlaybackState.copy(playbackEnabled = false)

      service.sendStateUpdate(DummyUIModel.TestPlaybackStatusUpdate.copy(playbackActive = false))

      assertSignalValue(model.radioPlaybackStateSignal, Some(Success(expectedState))) flatMap : _ =>
        service.sendStateUpdate(DummyUIModel.TestPlaybackStatusUpdate.copy(playbackActive = true))
        assertSignalValue(model.radioPlaybackStateSignal, Some(Success(DummyUIModel.TestRadioPlaybackState)))

  "favoritesSignal" should "return an ordered list with favorite sources" in :
    val expectedFavorites = List(
      RadioModel.RadioSource("s1", "SWR1", 8, favoriteIndex = Some(1), favoriteName = Some("SWR1")),
      RadioModel.RadioSource("s6", "AFN", 2, favoriteIndex = Some(2), favoriteName = None),
      RadioModel.RadioSource("s5", "ACTIVE", 5, favoriteIndex = Some(3), favoriteName = Some("ACTIVE"))
    )
    val model = createInitializedModel()

    assertSignalValue(model.favoritesSignal, Some(Success(expectedFavorites)))

  "showRadioSourceSelectionSignal" should "be false initially" in :
    val model = createInitializedModel()

    assertSignalValue(model.showRadioSourceSelectionSignal, false)

  it should "allow enabling it manually" in :
    val model = createInitializedModel()

    model.showRadioSourceSelection(visible = true)

    assertSignalValue(model.showRadioSourceSelectionSignal, true)

  it should "allow disabling it manually" in :
    val model = createInitializedModel()
    model.showRadioSourceSelection(visible = true)

    assertSignalValue(model.showRadioSourceSelectionSignal, true) flatMap : _ =>
      model.showRadioSourceSelection(visible = false)
      assertSignalValue(model.showRadioSourceSelectionSignal, false)

  it should "switch to false after a new source is selected" in :
    val service = new RadioServiceTestImpl:
      override def changeCurrentSource(id: String): Future[Unit] =
        Future.successful(())

    val model = createInitializedModel(service)
    model.showRadioSourceSelection(visible = true)

    assertSignalValue(model.showRadioSourceSelectionSignal, true) flatMap : _ =>
      model.changeRadioSource("anotherRadioSource")

      assertSignalValue(model.showRadioSourceSelectionSignal, false)

  "sortedRadioSourcesSignal" should "initially sort radio sources by their rankings" in :
    val expectedSources = radioSourcesByID("s2", "s1", "s4", "s6", "s3", "s8", "s7")
    val model = createInitializedModel()

    assertSignalValue(model.sortedRadioSourcesSignal, Some(Success(expectedSources)))

  it should "support the sort mode 'alphabetically'" in :
    val expectedSources = radioSourcesByID("s6", "s8", "s3", "s7", "s4", "s2", "s1")
    val model = createInitializedModel()
    model setRadioSourcesSortMode Alphabetic

    assertSignalValue(model.sortedRadioSourcesSignal, Some(Success(expectedSources)))

  /**
    * A test implementation of [[RadioService]] that provides some default
    * implementations for functions that are frequently used in tests. Commands
    * emit corresponding playback state updates, mimicking the behavior of the
    * player server.
    *
    * @param initState the initial state update sent on listener registration
    */
  private class RadioServiceTestImpl(initState: RadioModel.RadioPlaybackStatusUpdate =
                                     DummyUIModel.TestPlaybackStatusUpdate)
    extends RadioService(ServiceUrl):
    /** A var to track the number of state update listener registrations. */
    private val listenerRegistrationVar = Var(0)

    /** A promise to indicate the completion of the current WS connection. */
    private var promiseWebSocketConnection: Promise[Unit] = _

    /** Stores the listener function passed to _registerStateUpdateListener()_. */
    private var listener: RadioModel.RadioPlaybackStatusUpdate => Unit = _

    /** The most recent playback state update emitted by this service. */
    private var currentState: RadioModel.RadioPlaybackStatusUpdate = initState

    /** A signal to track the number of listener registrations. */
    val listenerRegistrationSignal: StrictSignal[Int] = listenerRegistrationVar.signal

    override def loadRadioSources(): Future[RadioModel.RadioSources] =
      Future.successful(DummyUIModel.DummyRadioSources)

    override def startPlayback(): Future[Unit] =
      emitState(currentState.copy(playbackActive = true))
      Future.successful(())

    override def stopPlayback(): Future[Unit] =
      emitState(currentState.copy(playbackActive = false))
      Future.successful(())

    override def changeCurrentSource(id: String): Future[Unit] =
      emitState(currentState.copy(currentSourceId = Some(id), replacementSourceId = None))
      Future.successful(())

    override def registerStateUpdateListener(l: RadioModel.RadioPlaybackStatusUpdate => Unit): Future[Unit] =
      if listener != null then
        // To test that this function is called only once, a second invocation resets the listener.
        listener = null
      else
        listener = l
        currentState = initState
        l(initState)

      listenerRegistrationVar.update(_ + 1)
      promiseWebSocketConnection = Promise()
      promiseWebSocketConnection.future

    /**
      * Makes sure that a listener function has been registered and invokes it
      * with the given state update.
      *
      * @param update the state update to pass to the listener
      */
    def sendStateUpdate(update: RadioModel.RadioPlaybackStatusUpdate): Unit =
      emitState(update)

    /**
      * Completes the WebSocket connection for receiving playback state updates
      * with the given result. This also resets the listener.
      *
      * @param result the result to complete the future for the connection
      */
    def completeRadioMessageConnection(result: Try[Unit] = Success(())): Unit =
      listener should not be null
      listener = null
      promiseWebSocketConnection.complete(result)

    /**
      * Stores the given state update and forwards it to the registered
      * listener.
      *
      * @param update the state update to emit
      */
    private def emitState(update: RadioModel.RadioPlaybackStatusUpdate): Unit =
      listener should not be null
      currentState = update
      listener(update)
  end RadioServiceTestImpl
