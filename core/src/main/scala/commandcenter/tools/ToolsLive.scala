package commandcenter.tools

import commandcenter.cache.ZCache
import commandcenter.util.{AppleScript, OS, ObjectiveC, PowerShellScript}
import zio.*
import zio.process.{Command as PCommand, ProcessInput}

import java.awt.datatransfer.{Clipboard, DataFlavor, StringSelection}
import java.awt.Toolkit
import java.io.{BufferedInputStream, InputStream}
import javax.sound.sampled.{AudioSystem, FloatControl, LineEvent}
import scala.util.Try

final case class ToolsLive(scriptCache: ZCache[String, String]) extends Tools {

  private val notifyFn: (String, String) => Task[String] =
    OS.os match {
      case OS.MacOS   => AppleScript.loadFunction2[String, String](scriptCache)("system/notify.applescript")
      case OS.Windows => PowerShellScript.loadFunction2[String, String](scriptCache)("system/notify.ps1")
      case _          => (message, title) => PCommand("notify-send", title, message).string
    }

  // Headless environments don't have a clipboard and throw `HeadlessException`
  private val clipboard: Option[Clipboard] =
    Try(Toolkit.getDefaultToolkit.getSystemClipboard).toOption

  // `Clipboard` is not thread-safe so we need to ensure it's only accessed one at a time.
  private val clipboardSemaphore: Semaphore = Unsafe.unsafe { implicit u =>
    Semaphore.unsafe.make(1)
  }

  // NSApplicationActivateIgnoringOtherApps
  def activate: Task[Unit] = sendToMacApp("activateWithOptions:", Long.box(2))

  // Unlike hiding the window, this also gives the focus back to the previous app
  def hide: Task[Unit] = sendToMacApp("hide")

  // Does nothing on other platforms, where showing and hiding the window is enough
  private def sendToMacApp(message: String, args: AnyRef*): Task[Unit] =
    ZIO.attempt {
      val app = ObjectiveC.send(ObjectiveC.classNamed("NSRunningApplication"), "currentApplication")
      ObjectiveC.send(app, message, args*)
    }.when(OS.os == OS.MacOS).unit

  def getClipboard: Task[String] =
    ZIO
      .foreach(clipboard) { c =>
        clipboardSemaphore.withPermit {
          ZIO.attemptBlocking {
            // Not using `isDataFlavorAvailable` here because technically it's a race condition unless we resort to locking.
            c.getData(DataFlavor.stringFlavor).asInstanceOf[String]
          }
        }
      }
      .someOrElse("")
      .orElseSucceed("")

  def setClipboard(text: String): Task[Unit] =
    OS.os match {
      // Unlike AWT, this also works in a native image
      case OS.MacOS =>
        PCommand("pbcopy")
          .env(Map("LC_ALL" -> "en_US.UTF-8")) // Non-ASCII text gets garbled in other locales
          .stdin(ProcessInput.fromUTF8String(text))
          .successfulExitCode
          .unit

      case _ =>
        ZIO
          .foreach(clipboard) { c =>
            clipboardSemaphore.withPermit {
              ZIO.attemptBlocking {
                c.setContents(new StringSelection(text), null)
              }
            }
          }
          .unit
    }

  def beep: Task[Unit] = ZIO.attempt(Toolkit.getDefaultToolkit.beep())

  def notify(message: String, title: String): Task[Unit] = notifyFn(message, title).unit

  def playSound(inputStream: InputStream): Task[Unit] =
    ZIO.scoped {
      for {
        audioInputStream <- ZIO.fromAutoCloseable(
                              ZIO.attemptBlocking(AudioSystem.getAudioInputStream(new BufferedInputStream(inputStream)))
                            )
        clip <- ZIO.fromAutoCloseable(ZIO.attemptBlocking(AudioSystem.getClip))
        // Listener is registered before `start` so the STOP event can't be missed
        _ <- ZIO.async[Any, Throwable, Unit] { cb =>
               clip.addLineListener(e => if (e.getType == LineEvent.Type.STOP) cb(ZIO.unit))

               try {
                 clip.open(audioInputStream)
                 clip.getControl(FloatControl.Type.MASTER_GAIN).asInstanceOf[FloatControl].setValue(-15) // decibels
                 clip.start()
               } catch {
                 case t: Throwable => cb(ZIO.fail(t))
               }
             }
      } yield ()
    }
}

object ToolsLive {

  def make: TaskLayer[Tools] =
    ZLayer {
      ZIO.runtime[Any].map(runtime => ToolsLive(ZCache.ofClasspathResources()(runtime)))
    }
}
