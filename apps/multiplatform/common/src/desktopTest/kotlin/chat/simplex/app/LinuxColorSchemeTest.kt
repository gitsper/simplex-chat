package chat.simplex.app

import chat.simplex.common.platform.parsePortalColorScheme
import chat.simplex.common.platform.parsePortalColorSchemeChanged
import chat.simplex.common.platform.systemIsDark
import kotlin.test.Test
import kotlin.test.assertEquals

// ./gradlew :common:desktopTest --tests chat.simplex.app.LinuxColorSchemeTest
class LinuxColorSchemeTest {
  @Test
  fun testParsePortalReply() {
    // gdbus call ... --method org.freedesktop.portal.Settings.ReadOne org.freedesktop.appearance color-scheme
    assertEquals(0, parsePortalColorScheme("(<uint32 0>,)\n"))
    assertEquals(1, parsePortalColorScheme("(<uint32 1>,)\n"))
    assertEquals(2, parsePortalColorScheme("(<uint32 2>,)\n"))
    // the same with Settings.Read
    assertEquals(1, parsePortalColorScheme("(<<uint32 1>>,)\n"))
    assertEquals(2, parsePortalColorScheme("(<<uint32 2>>,)\n"))
    // gdbus prints errors to stderr
    assertEquals(null, parsePortalColorScheme(""))
    assertEquals(null, parsePortalColorScheme("(<'dark'>,)\n"))
    assertEquals(null, parsePortalColorScheme("(<uint32 99999999999>,)\n"))
  }

  @Test
  fun testParsePortalSignal() {
    val changed = "/org/freedesktop/portal/desktop: org.freedesktop.portal.Settings.SettingChanged"
    assertEquals(1, parsePortalColorSchemeChanged("$changed ('org.freedesktop.appearance', 'color-scheme', <uint32 1>)"))
    assertEquals(2, parsePortalColorSchemeChanged("$changed ('org.freedesktop.appearance', 'color-scheme', <uint32 2>)"))
    assertEquals(0, parsePortalColorSchemeChanged("$changed ('org.freedesktop.appearance', 'color-scheme', <uint32 0>)"))
    assertEquals(null, parsePortalColorSchemeChanged("$changed ('org.freedesktop.appearance', 'contrast', <uint32 1>)"))
    assertEquals(null, parsePortalColorSchemeChanged("$changed ('org.freedesktop.appearance', 'accent-color', <(0.1, 0.2, 0.3)>)"))
    assertEquals(null, parsePortalColorSchemeChanged("$changed ('org.gnome.desktop.interface', 'color-scheme', <'prefer-dark'>)"))
    assertEquals(null, parsePortalColorSchemeChanged("Monitoring signals on object /org/freedesktop/portal/desktop owned by org.freedesktop.portal.Desktop"))
    assertEquals(null, parsePortalColorSchemeChanged("The name org.freedesktop.portal.Desktop is owned by :1.37"))
  }

  @Test
  fun testPortalBeforeDetector() {
    val detector = { error("detector is not used when the portal has the preference") }
    assertEquals(true, systemIsDark(1, detector))
    assertEquals(false, systemIsDark(2, detector))
    // no preference, unknown value, no portal
    for (scheme in listOf(0, 3, null)) {
      assertEquals(true, systemIsDark(scheme) { true })
      assertEquals(false, systemIsDark(scheme) { false })
    }
  }
}
