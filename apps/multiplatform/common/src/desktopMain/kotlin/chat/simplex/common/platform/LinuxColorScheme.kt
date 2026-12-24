package chat.simplex.common.platform

import java.util.concurrent.TimeUnit
import kotlin.concurrent.thread

// The setting org.freedesktop.appearance color-scheme of XDG desktop portal: 0 - no preference, 1 - dark, 2 - light.
// It is read with gdbus, that is a part of glib as gsettings used by jSystemThemeDetector, to avoid a D-Bus library.

private val portalArgs = listOf("--session", "--dest", "org.freedesktop.portal.Desktop", "--object-path", "/org/freedesktop/portal/desktop")

private val uint32Regex = Regex("""<uint32 (\d+)>""")

private val colorSchemeChangedRegex = Regex("""\.Settings\.SettingChanged \('org\.freedesktop\.appearance', 'color-scheme', <uint32 (\d+)>\)""")

// The reply of Settings.ReadOne is "(<uint32 1>,)", of Settings.Read (the only method before portal 1.17) - "(<<uint32 1>>,)"
internal fun parsePortalColorScheme(reply: String): Int? =
  uint32Regex.find(reply)?.groupValues?.get(1)?.toIntOrNull()

// The line of gdbus monitor:
// /org/freedesktop/portal/desktop: org.freedesktop.portal.Settings.SettingChanged ('org.freedesktop.appearance', 'color-scheme', <uint32 1>)
internal fun parsePortalColorSchemeChanged(line: String): Int? =
  colorSchemeChangedRegex.find(line)?.groupValues?.get(1)?.toIntOrNull()

// Without the portal, or when it has no preference, the theme is the one detected by jSystemThemeDetector
internal fun systemIsDark(portalColorScheme: Int?, detectorIsDark: () -> Boolean): Boolean = when (portalColorScheme) {
  1 -> true
  2 -> false
  else -> detectorIsDark()
}

private fun portalSettingsCall(method: String): Int? {
  val args = listOf("--timeout", "1", "--method", "org.freedesktop.portal.Settings.$method", "org.freedesktop.appearance", "color-scheme")
  val process = ProcessBuilder(listOf("gdbus", "call") + portalArgs + args)
    .redirectError(ProcessBuilder.Redirect.DISCARD)
    .start()
  if (!process.waitFor(2, TimeUnit.SECONDS)) {
    process.destroy()
    throw java.io.IOException("gdbus call timeout")
  }
  return parsePortalColorScheme(process.inputStream.bufferedReader().readText())
}

// No logging here: it is called while the theme is initialized
private fun readPortalColorScheme(): Int? = try {
  portalSettingsCall("ReadOne") ?: portalSettingsCall("Read")
} catch (e: Exception) {
  null
}

internal class LinuxColorScheme {
  @Volatile
  var scheme: Int? = readPortalColorScheme()
    private set

  // gdbus monitor waits for signals without polling. It also prints when the portal gets an owner,
  // at start and when the portal is restarted - the setting is read again then.
  fun monitor(onChange: () -> Unit) {
    val process = try {
      ProcessBuilder(listOf("gdbus", "monitor") + portalArgs)
        .redirectError(ProcessBuilder.Redirect.DISCARD)
        .start()
    } catch (e: Exception) {
      Log.w(TAG, "Error monitoring color scheme: ${e.message}")
      return
    }
    Runtime.getRuntime().addShutdownHook(Thread { process.destroy() })
    thread(isDaemon = true, name = "color-scheme-monitor") {
      try {
        process.inputStream.bufferedReader().forEachLine { line ->
          val s = if (line.contains(" is owned by ")) readPortalColorScheme() else parsePortalColorSchemeChanged(line) ?: return@forEachLine
          if (s != scheme) {
            scheme = s
            onChange()
          }
        }
      } catch (e: Exception) {
        Log.e(TAG, "Error monitoring color scheme: ${e.stackTraceToString()}")
      }
    }
  }
}
