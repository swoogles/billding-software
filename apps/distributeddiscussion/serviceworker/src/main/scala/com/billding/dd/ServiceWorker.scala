package com.billding.dd

import org.scalajs.dom
import org.scalajs.dom.ServiceWorkerGlobalScope
import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobalScope

@js.native
@JSGlobalScope
object ServiceWorkerScope extends js.Object:
  val self: ServiceWorkerGlobalScope = js.native

object ServiceWorker:
  def main(args: Array[String]): Unit =
    val sw = ServiceWorkerScope.self
    
    sw.addEventListener("install", (e: dom.Event) => {
      println("Service worker installed")
    })
    
    sw.addEventListener("activate", (e: dom.Event) => {
      println("Service worker activated")
    })
    
    sw.addEventListener("fetch", (e: dom.FetchEvent) => {
      // For now, just pass through to network
      // TODO: Add offline caching strategy
    })
