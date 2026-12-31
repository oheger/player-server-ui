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

package com.github.oheger.playerserverui.service

import com.github.oheger.playerserverui.model.RadioModel
import com.github.oheger.playerserverui.model.RadioModel.RadioPlaybackStatusUpdate
import com.raquo.airstream.core.{EventStream, Observer}
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.BeforeAndAfterAll
import org.scalatest.compatible.Assertion
import org.scalatest.flatspec.AsyncFlatSpec
import org.scalatest.matchers.should.Matchers
import sttp.capabilities.WebSockets
import sttp.client3.testing.SttpBackendStub
import sttp.client3.{HttpError, Request, Response, SttpClientException}
import sttp.model.{Method, StatusCode}
import sttp.ws.WebSocketFrame
import sttp.ws.testing.WebSocketStub
import zio.json.*

import java.io.IOException
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.concurrent.duration.*

object RadioServiceSpec:
  /** The scheme of the server URI. */
  private val Scheme = "http"

  /** The host of the server URI. */
  private val ServerHost = "192.168.171.12"

  /** The port of the server URI. */
  private val ServerPort = 8088

  /** The base URL for the player service. */
  private val BaseUrl = s"$Scheme://$ServerHost:$ServerPort"

  /** The path prefix for invoking the radio API. */
  private val RadioApiPrefix = List("api", "radio")

  /** The default timeout when waiting for a test to succeed. */
  private val DefaultTimeout = 3.seconds

  /** An encoder to convert playback state updates to JSON. */
  private implicit val statusUpdateEncoder: JsonEncoder[RadioPlaybackStatusUpdate] =
    DeriveJsonEncoder.gen[RadioPlaybackStatusUpdate]

  /**
    * Creates the backend to be used for tests.
    *
    * @return the test backend
    */
  private def createTestBackend(): SttpBackendStub[Future, WebSockets] =
    SttpBackendStub.asynchronousFuture

  /**
    * Helper function to check the URI of a request. This function tests whether
    * the URL points to the correct server and the API endpoint. A test function
    * can then test the additional path segments.
    *
    * @param request the request whose URI is to be checked
    * @param prefix  the path prefix for the request
    * @param scheme  the expected URI scheme
    * @param f       the test function for the path segments (without the leading
    *                "api" path)
    * @return a flag whether the test is successful
    */
  private def checkUri(request: Request[?, ?],
                       prefix: List[String] = RadioApiPrefix,
                       scheme: String = Scheme)
                      (f: Seq[String] => Boolean): Boolean =
    val uri = request.uri
    uri.scheme.contains(scheme) && uri.host.contains(ServerHost) && uri.port.contains(ServerPort) &&
      uri.path.startsWith(prefix) && f(uri.path.drop(prefix.size))

  /**
    * Returns a [[Promise]] that can be used for an asynchronous test. The
    * promise is configured to fail after a given timeout.
    *
    * @param timeout the timeout for the promise
    * @param owner   the owner for observer registrations
    * @tparam T the result type of the promise
    * @return the promise with a timeout
    */
  private def promiseWithTimeout[T](timeout: Duration = DefaultTimeout)(implicit owner: ManualOwner): Promise[T] =
    val promise = Promise[T]()
    val timeoutStream = EventStream.delay(DefaultTimeout.toMillis.toInt, (), emitOnce = true)
    val observer = Observer[Unit] { _ =>
      promise.tryFailure(new IllegalStateException("Promise did not complete within timeout."))
    }
    timeoutStream.addObserver(observer)
    promise

end RadioServiceSpec

/**
  * Test class for [[RadioService]].
  */
class RadioServiceSpec extends AsyncFlatSpec, BeforeAndAfterAll, Matchers:

  import RadioServiceSpec.*

  /**
    * The execution context for asynchronous checks of ScalaTest. This must be
    * the context used by Scala.js.
    */
  implicit override def executionContext: ExecutionContext =
    scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

  /** An owner for airstream subscriptions. */
  given owner: ManualOwner = new ManualOwner

  override protected def afterAll(): Unit =
    owner.killSubscriptions()
    super.afterAll()

  "RadioService" should "return the available radio sources" in :
    val sourcesJson =
      """
        |{
        |  "sources": [
        |    {
        |      "id": "id1",
        |      "name": "testSource",
        |      "ranking": 10
        |    },
        |    {
        |      "id": "id2",
        |      "name": "anotherSource",
        |      "ranking": 0
        |    }
        |  ]
        |}
        |""".stripMargin
    val expectedSources = List(
      RadioModel.RadioSource("id1", "testSource", 10),
      RadioModel.RadioSource("id2", "anotherSource", 0),
    )

    val testBackend = createTestBackend()
      .whenRequestMatches: request =>
        checkUri(request)(path => path.toList == List("sources")) && request.method == Method.GET
      .thenRespond(sourcesJson)

    val service = new RadioService(testBackend, BaseUrl)
    service.loadRadioSources() map : sources =>
      sources.sources should contain theSameElementsAs expectedSources

  it should "handle a failure status when querying radio sources" in :
    val testBackend = createTestBackend()
      .whenRequestMatches(_ => true)
      .thenRespond(Response("", StatusCode.BadRequest))

    val service = new RadioService(testBackend, BaseUrl)
    val futEx = recoverToExceptionIf[HttpError[_]]:
      service.loadRadioSources()

    futEx map (ex => ex.getMessage should include(StatusCode.BadRequest.code.toString))

  it should "handle a failed future when querying radio sources" in :
    val exception = new IOException("test exception")
    val testBackend = createTestBackend()
      .whenRequestMatches(_ => true)
      .thenRespond(throw exception)

    val service = new RadioService(testBackend, BaseUrl)
    val futEx = recoverToExceptionIf[SttpClientException]:
      service.loadRadioSources()

    futEx map (ex => ex.cause should be(exception))

  it should "start radio playback" in :
    val testBackend = createTestBackend()
      .whenRequestMatches: request =>
        checkUri(request)(path => path.toList == List("playback", "start")) && request.method == Method.POST
      .thenRespond("", StatusCode.Ok)

    val service = new RadioService(testBackend, BaseUrl)

    service.startPlayback().map(_ should be(()))

  it should "handle an unexpected status code when starting radio playback" in :
    val testBackend = createTestBackend()
      .whenRequestMatches: request =>
        checkUri(request)(path => path.toList == List("playback", "start")) && request.method == Method.POST
      .thenRespond("", StatusCode.InternalServerError)

    val service = new RadioService(testBackend, BaseUrl)
    val futEx = recoverToExceptionIf[HttpError[_]]:
      service.startPlayback()

    futEx map (ex => ex.getMessage should include(StatusCode.InternalServerError.code.toString))

  it should "stop radio playback" in :
    val testBackend = createTestBackend()
      .whenRequestMatches: request =>
        checkUri(request)(path => path.toList == List("playback", "stop")) && request.method == Method.POST
      .thenRespond("", StatusCode.Ok)

    val service = new RadioService(testBackend, BaseUrl)

    service.stopPlayback().map(_ should be(()))

  it should "handle an exception when stopping radio playback" in :
    val exception = new IOException("Test exception when stopping playback.")
    val testBackend = createTestBackend()
      .whenRequestMatches: request =>
        checkUri(request)(path => path.toList == List("playback", "stop")) && request.method == Method.POST
      .thenRespond(throw exception)

    val service = new RadioService(testBackend, BaseUrl)
    val futEx = recoverToExceptionIf[SttpClientException]:
      service.stopPlayback()

    futEx map (ex => ex.getCause should be(exception))

  it should "switch to another radio source" in :
    val RadioSourceID = "nextCurrentRadioSource"
    val testBackend = createTestBackend()
      .whenRequestMatches: request =>
        checkUri(request)(path => path.toList == List("sources", "current", RadioSourceID)) &&
          request.method == Method.POST
      .thenRespond("", StatusCode.Ok)

    val service = new RadioService(testBackend, BaseUrl)

    service.changeCurrentSource(RadioSourceID).map(_ should be(()))

  it should "handle an unexpected status code when switching to another source" in :
    val testBackend = createTestBackend()
      .whenRequestMatches: request =>
        checkUri(request)(_.toList.take(2) == List("sources", "current")) && request.method == Method.POST
      .thenRespond("", StatusCode.NotFound)

    val service = new RadioService(testBackend, BaseUrl)
    val futEx = recoverToExceptionIf[HttpError[_]]:
      service.changeCurrentSource("someSourceID")

    futEx map (ex => ex.getMessage should include(StatusCode.NotFound.code.toString))

  it should "handle an exception when switching to another source" in :
    val exception = new IOException("Test exception when switching to a radio source.")
    val testBackend = createTestBackend()
      .whenRequestMatches: request =>
        checkUri(request)(_.toList.take(2) == List("sources", "current")) && request.method == Method.POST
      .thenRespond(throw exception)

    val service = new RadioService(testBackend, BaseUrl)
    val futEx = recoverToExceptionIf[SttpClientException]:
      service.changeCurrentSource("failureSource")

    futEx map (ex => ex.getCause should be(exception))

  it should "support shutting down the server" in :
    val promiseInvocation = Promise[Assertion]()

    val testBackend = createTestBackend()
      .whenRequestMatches: request =>
        checkUri(request, List("api"))(_.toList == List("shutdown")) && request.method == Method.POST
      .thenRespond:
        promiseInvocation.success(true shouldBe true)
        throw new IOException("Server shutting down.")
    val service = new RadioService(testBackend, BaseUrl)
    service.shutdown()

    promiseInvocation.future

  it should "support registering a listener for playback state updates" in :
    val stateUpdates = List(
      RadioPlaybackStatusUpdate(Some("someSource"), None, playbackActive = true, None),
      RadioPlaybackStatusUpdate(Some("someSource"), Some("replacement"), playbackActive = true, Some("some title"))
    )
    val webSocketStub = WebSocketStub.initialReceive(
      stateUpdates.map(update => WebSocketFrame.text(update.toJson))
    )
    val testBackend = createTestBackend()
      .whenRequestMatches: request =>
        checkUri(request, scheme = "ws")(_.toList == List("state-changes"))
      .thenRespond(webSocketStub)

    val service = new RadioService(testBackend, BaseUrl)
    val promiseUpdates = promiseWithTimeout[List[RadioPlaybackStatusUpdate]]()
    var updates = List.empty[RadioPlaybackStatusUpdate]
    val listener: RadioPlaybackStatusUpdate => Unit = update =>
      updates = update :: updates
      if updates.size >= 2 then promiseUpdates.success(updates)

    service.registerStateUpdateListener(listener)

    promiseUpdates.future map : updates =>
      updates should contain theSameElementsAs stateUpdates

  it should "handle an exception when registering a state update listener" in :
    val testBackend = createTestBackend()
      .whenAnyRequest
      .thenRespond("", StatusCode.Forbidden)

    val service = new RadioService(testBackend, BaseUrl)
    val futEx = recoverToExceptionIf[HttpError[_]]:
      service.registerStateUpdateListener(_ => ())

    futEx map (ex => ex.getMessage should include(StatusCode.Forbidden.code.toString))

  it should "ignore web socket messages that cannot be deserialized to playback state updates" in :
    val stateUpdate = RadioPlaybackStatusUpdate(Some("currentSource"), None, playbackActive = false, None)
    val webSocketStub = WebSocketStub.initialReceive(
      List("This is an unexpected message", stateUpdate.toJson).map(WebSocketFrame.text)
    )
    val testBackend = createTestBackend()
      .whenAnyRequest
      .thenRespond(webSocketStub)

    val service = new RadioService(testBackend, BaseUrl)
    val promiseUpdate = promiseWithTimeout[RadioPlaybackStatusUpdate]()
    val listener: RadioPlaybackStatusUpdate => Unit = update =>
      promiseUpdate.success(update)

    service.registerStateUpdateListener(listener)

    promiseUpdate.future map : update =>
      update should be(stateUpdate)
