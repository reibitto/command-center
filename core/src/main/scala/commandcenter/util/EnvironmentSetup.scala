package commandcenter.util

import java.awt.datatransfer.{DataFlavor, SystemFlavorMap}
import scala.util.control.NonFatal

object EnvironmentSetup {

  // This attempts to suppress the annoying IntelliJ data flavor errors in the logs:
  // https://stackoverflow.com/a/78788963/4094147
  def setup(): Unit =
    try {
      val flavorMap = SystemFlavorMap.getDefaultFlavorMap.asInstanceOf[SystemFlavorMap]

      flavorMap.addFlavorForUnencodedNative(
        "JAVA_DATAFLAVOR:application/x-java-jvm-local-objectref; class=com.intellij.codeInsight.editorActions.FoldingData",
        DataFlavor.getTextPlainUnicodeFlavor
      )

      flavorMap.addFlavorForUnencodedNative(
        "JAVA_DATAFLAVOR:application/x-java-serialized-object; class=com.intellij.openapi.editor.impl.EditorCopyPasteHelperImpl$CopyPasteOptionsTransferableData",
        DataFlavor.getTextPlainUnicodeFlavor
      )
    } catch {
      // A native image on macOS can't load AWT
      case NonFatal(_) | _: LinkageError => ()
    }

}
