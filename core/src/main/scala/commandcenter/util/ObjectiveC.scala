package commandcenter.util

import com.sun.jna.{NativeLibrary, Pointer}

/** Calls macOS APIs that have no Java equivalent. Only usable on macOS. */
object ObjectiveC {
  private lazy val runtime: NativeLibrary = NativeLibrary.getInstance("objc")

  def classNamed(name: String): Pointer = runtime.getFunction("objc_getClass").invokePointer(Array(name))

  def send(receiver: Pointer, message: String, args: AnyRef*): Pointer = {
    val selector = runtime.getFunction("sel_registerName").invokePointer(Array(message))
    runtime.getFunction("objc_msgSend").invokePointer(Array[AnyRef](receiver, selector) ++ args)
  }
}
