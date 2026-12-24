package chat.simplex.common.ui.theme

import androidx.compose.runtime.Composable
import chat.simplex.common.platform.Log
import chat.simplex.common.platform.TAG
import chat.simplex.common.platform.desktopPlatform
import chat.simplex.common.platform.isInNightMode
import chat.simplex.common.platform.linuxColorScheme
import chat.simplex.common.platform.systemIsDark
import chat.simplex.common.platform.systemThemeDetector
import com.jthemedetecor.OsThemeDetector

private val detector: OsThemeDetector? = systemThemeDetector
  ?.apply {
    registerListener { dark -> reactOnDarkThemeChanges(systemIsDark(linuxColorScheme?.scheme) { dark }) }
    if (desktopPlatform.isLinux()) Runtime.getRuntime().addShutdownHook(Thread(::stopGsettingsMonitor))
  }

private fun stopGsettingsMonitor() =
  ProcessHandle.current().children()
    .filter { it.info().command().orElse("").contains("gsettings") }
    .forEach { it.destroy() }

private val colorScheme = linuxColorScheme
  ?.apply { monitor { reactOnDarkThemeChanges(isInNightMode()) } }

// TODO: explore possibility to use
//@Composable
//actual fun isSystemInDarkTheme(): Boolean = androidx.compose.foundation.isSystemInDarkTheme()

@Composable
actual fun isSystemInDarkTheme(): Boolean = try {
  systemIsDark(colorScheme?.scheme) { detector?.isDark ?: false }
}
catch (e: Exception) {
  Log.e(TAG, e.stackTraceToString())
  /* On Mac this code can produce exception */
  false
}
