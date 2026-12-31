# Notification System

## Table of Contents

1. [Overview](#1-overview)
2. [NtfManager Abstract Class](#2-ntfmanager-abstract-class)
3. [Android Notification Manager](#3-android-notification-manager)
4. [Desktop Notification Manager](#4-desktop-notification-manager)
5. [Android Background Messaging](#5-android-background-messaging)
6. [Notification Privacy](#6-notification-privacy)
7. [Source Files](#7-source-files)

## Executive Summary

SimpleX Chat uses platform-specific notification strategies. The common `NtfManager` abstract class defines the notification contract with shared helper methods for message, contact, and call notifications. Android implements a full notification system with channels, grouped summaries, full-screen call intents, and a foreground service (`SimplexService`) or periodic `WorkManager` tasks for background message fetching. Desktop uses the TwoSlices library (with OS-native fallbacks) for system notifications. Notification privacy is controlled via `NotificationPreviewMode` (MESSAGE, CONTACT, HIDDEN).

---

## 1. Overview

Notifications serve three purposes in SimpleX Chat:

1. **Message notifications** -- alert users to new messages when the app is not focused on the relevant chat.
2. **Call notifications** -- high-priority alerts for incoming WebRTC calls, with full-screen intent support on Android for lock-screen scenarios.
3. **Contact events** -- notifications for contact connection and contact request events.

The architecture uses an abstract `NtfManager` in common code with platform-specific `actual` implementations. On Android, background message delivery requires a foreground service or periodic WorkManager tasks since SimpleX does not use push notifications (no Firebase/APNs dependency for privacy).

---

<a id="NtfManager"></a>
<a id="ntfManager"></a>

## 2. NtfManager Abstract Class

[`NtfManager.kt`](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt) (139 lines, commonMain)

The global `ntfManager` instance is declared at [line 18](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L18) and initialized by each platform at startup.

### Concrete methods

| Method | Line | Description |
|---|---|---|
| `notifyContactConnected` | [L27](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L27) | Displays "contact connected" notification for a `Contact` |
| `notifyContactRequestReceived` | [L34](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L34) | Shows contact request notification with an "Accept" action button |
| `notifyMessageReceived` | [L45](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L45) | Conditionally shows message notification based on `ntfsEnabled`, `showNotification`, and whether user is viewing that chat; `showNotification` is false for a silent item (`CIMeta.silent`, priority -1). A high priority item has `userMention`, so it notifies also in mode "Mentions". For `chatItemUpdated`, `chatItemUpdateNotify` calls it for a raise to high priority (the new item is high priority and the previous one is not) and for an update as new (`ChatItem.isAsNew`: `itemTs` differs from the previous item), and in the active profile also when the update added the chat; a raise and an update as new notify once, for an unread and for a read item |
| `chatActions` | [L61](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L61) | Actions of a message notification: none under SimpleX Lock (`performLA`), for a remote host, for a profile that is not active, for a chat other than a direct chat or the main scope of a group; `MARK_READ`, and `REPLY` when the preview mode is `MESSAGE` and the user can send to the chat |
| `contactRequestActions` | [L75](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L75) | Actions of a contact request notification: `ACCEPT_CONTACT_REQUEST`, none under SimpleX Lock (`performLA`). Used on Android and desktop |
| `replyAction` | [L79](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L79) | Sends the text of a notification reply with `apiSendMessages` and adds the sent item to the chat model, after `chatActions` of the chat in the model allow `REPLY` again; when sent, marks the chat read and cancels its notifications, as `markReadAction` does |
| `markReadAction` | [L109](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L109) | Marks the chat read with `markChatRead`, as the chat list does, and cancels its notifications |
| `notifyReactionReceived` | [L232](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L232) | Shows a notification for a reaction that `reactionNotifies` accepts (added by another party to a message of the user that is not deleted; not by a blocked member; not to a post sent as a channel; the chat not muted, and "Mentions" counts it as a reply), under the same condition on the open chat as `notifyMessageReceived`. The text is "reacted 👍 to: text" with secrets hidden, with the member's name in a group; platforms show "new reaction" when the preview mode hides the text (`displayReactionNotification`). No unread counter changes. It replaces the notification of the chat and records the reaction in `reactionNtfs` |
| `reactionRemoved` | [L254](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L254) | When the removed reaction is the one recorded for the chat (a message notification clears the record) and the chat has a notification, cancels it and shows the last item of the chat again if it is unread |
| `acceptContactRequestAction` | [L120](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L120) | Accepts a contact request from a notification action |
| `openChatAction` | [L138](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L138) | Opens a specific chat from a notification tap, switching user if needed |
| `showChatsAction` | [L153](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L153) | Opens the chat list, switching user if needed |
| `acceptCallAction` | [L167](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L167) | Accepts a call invitation from a notification action |

### Abstract methods

| Method | Line | Description |
|---|---|---|
| `notifyCallInvitation` | [L178](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L178) | Show call notification; returns `true` if notification was shown |
| `displayMessageNotification` | [L184](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L184) | Open; displays a message notification with `chatActions`. The default calls `displayNotification` without actions; Android adds the actions, and desktop adds the reply field on Linux ([displayMessageNotification](#displaymessagenotification)) |
| `displayNotification` | [L182](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L182) | Display a message notification with optional image and action buttons |
| `cancelCallNotification` | [L186](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L186) | Cancel the active call notification |
| `hasNotificationsForChat` | [L179](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L179) | Check if notifications exist for a given chat |
| `cancelNotificationsForChat` | [L180](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L180) | Cancel all notifications for a specific chat |
| `cancelNotificationsForUser` | [L181](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L181) | Cancel all notifications for a user profile |
| `cancelAllNotifications` | [L187](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L187) | Cancel all notifications |
| `showMessage` | [L188](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L188) | Show a simple title+text notification |
| `androidCreateNtfChannelsMaybeShowAlert` | [L190](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L190) | Android-only: create notification channels (triggers permission prompt on Android 13+) |

### Private helpers

- `awaitChatStartedIfNeeded` ([line 109](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L109)): Waits up to 30 seconds for chat initialization (handles database decryption delay).
- `hideSecrets` ([line 122](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt#L122)): Replaces `Format.Secret` formatted text with `"..."` in notification previews.

---

## 3. Android Notification Manager

[`NtfManager.android.kt`](../../android/src/main/java/chat/simplex/app/model/NtfManager.android.kt) (331 lines)

Implemented as a Kotlin `object` (singleton) in the Android module.

### Notification channels

| Channel | Constant | Importance | Purpose |
|---|---|---|---|
| Messages | `MessageChannel` (`chat.simplex.app.MESSAGE_NOTIFICATION`) | HIGH | All chat message notifications |
| Calls | `CallChannel` (`chat.simplex.app.CALL_NOTIFICATION_2`) | HIGH | Incoming call alerts with custom ringtone and vibration |

Channel creation happens in `createNtfChannelsMaybeShowAlert()` ([line 298](../../android/src/main/java/chat/simplex/app/model/NtfManager.android.kt#L298)). Old channel IDs (`CALL_NOTIFICATION`, `CALL_NOTIFICATION_1`, `LOCK_SCREEN_CALL_NOTIFICATION`) are explicitly deleted.

### displayNotification (messages)

[Line 102](../../android/src/main/java/chat/simplex/app/model/NtfManager.android.kt#L102):

- Uses `NotificationCompat.Builder` with `MessageChannel`.
- Groups notifications using `MessageGroup` with `GROUP_ALERT_CHILDREN` behavior.
- Applies rate limiting: silent mode if notification for the same `(userId, chatId)` was shown within 30 seconds (`msgNtfTimeoutMs`).
- Creates a group summary notification ([line 142](../../android/src/main/java/chat/simplex/app/model/NtfManager.android.kt#L142)) with `setGroupSummary(true)`.
- Content intent uses `TaskStackBuilder` for proper back stack.
- Supports `NotificationAction.ACCEPT_CONTACT_REQUEST` action buttons via `NtfActionReceiver` broadcast receiver. The Accept button is added only when `contactRequestActions()` allows it (not under SimpleX Lock); without it the notification keeps the contact request's large icon and alert.
- Message notifications have the `chatActions` of common `NtfManager`, built by `messageNtfBuilder()` ([line 158](../../android/src/main/java/chat/simplex/app/model/NtfManager.android.kt#L158)): **Reply** with a `RemoteInput` (a mutable `PendingIntent` on Android 12+, as `RemoteInput` fills the intent) and **Mark read** (immutable). Their request code is `chatId.hashCode()`, so the actions of different chats don't replace each other's extras.
- A sent reply marks the chat read and removes the notification. When the reply was not sent, `updateNotificationReplyNotSent()` ([line 201](../../android/src/main/java/chat/simplex/app/model/NtfManager.android.kt#L201)) posts the notification again, silently, with "Error sending message" as subtext, and the chat stays unread. Android shows a progress indicator on the reply until the notification is updated or removed.

### notifyCallInvitation

[Line 160](../../android/src/main/java/chat/simplex/app/model/NtfManager.android.kt#L160):

- Returns `false` (no notification) if app is in foreground -- in-app alert is used instead.
- **Lock screen / screen off**: Uses `setFullScreenIntent` with a `PendingIntent` to `CallActivity`.
- **Foreground / unlocked**: Uses regular notification with Accept/Reject action buttons and a custom ringtone (`ring_once` raw resource).
- Notification flags include `FLAG_INSISTENT` for repeating sound and vibration.
- Call notification channel vibration pattern: `[250, 250, 0, 2600]` ms.

### Cancel operations

| Method | Line | Description |
|---|---|---|
| `cancelNotificationsForChat` | [L75](../../android/src/main/java/chat/simplex/app/model/NtfManager.android.kt#L75) | Cancels by `chatId.hashCode()`, cleans up group summary if no children remain |
| `cancelNotificationsForUser` | [L88](../../android/src/main/java/chat/simplex/app/model/NtfManager.android.kt#L88) | Iterates and cancels all notifications for a given `userId` |
| `cancelCallNotification` | [L261](../../android/src/main/java/chat/simplex/app/model/NtfManager.android.kt#L261) | Cancels the singleton call notification (`CallNotificationId = -1`) |
| `cancelAllNotifications` | [L265](../../android/src/main/java/chat/simplex/app/model/NtfManager.android.kt#L265) | Cancels all via `NotificationManager.cancelAll()` |

### NtfActionReceiver

[Line 311](../../android/src/main/java/chat/simplex/app/model/NtfManager.android.kt#L311): A `BroadcastReceiver` that handles notification action intents:
- `ACCEPT_CONTACT_REQUEST` -- calls `ntfManager.acceptContactRequestAction()` when `contactRequestActions()` still allows it; under SimpleX Lock (turned on after the notification was shown) it does nothing, and the notification stays, so tapping it opens the app through the lock screen
- `REPLY` -- calls `ntfManager.replyAction()` with the `RemoteInput` text; updates the notification when the reply was not sent
- `MARK_READ` -- calls `ntfManager.markReadAction()`
- `RejectCallAction` -- calls `callManager.endCall()` on the invitation

---

## 4. Desktop Notification Manager

[`NtfManager.desktop.kt`](../../common/src/desktopMain/kotlin/chat/simplex/common/model/NtfManager.desktop.kt) (305 lines)

Implemented as a Kotlin `object` using the [TwoSlices](https://github.com/sshtools/two-slices) library (`Toast` builder API) for cross-platform desktop notifications.

### displayNotification

[Line 108](../../common/src/desktopMain/kotlin/chat/simplex/common/model/NtfManager.desktop.kt#L108):

- Suppresses if `!user.showNotifications`.
- Respects `NotificationPreviewMode` for title and content.
- Calls `displayNotificationViaLib()` ([line 223](../../common/src/desktopMain/kotlin/chat/simplex/common/model/NtfManager.desktop.kt#L223)) which builds a `Toast` with title, content, icon, action buttons, and default action.
- The action buttons are those of `allowedActions()` ([line 205](../../common/src/desktopMain/kotlin/chat/simplex/common/model/NtfManager.desktop.kt#L205)): `ACCEPT_CONTACT_REQUEST` only when `contactRequestActions()` allows it (not under SimpleX Lock), and its action checks `contactRequestActions()` again when clicked, so it does nothing when SimpleX Lock was turned on after the notification was shown. Without the button the notification keeps the contact request's large icon, which is chosen by the actions passed in.
- Icon images are written to a temporary PNG file via `prepareIconPath()` ([line 262](../../common/src/desktopMain/kotlin/chat/simplex/common/model/NtfManager.desktop.kt#L262)).
- Default action on click opens the relevant chat via `openChatAction()`.

### displayMessageNotification

[Line 127](../../common/src/desktopMain/kotlin/chat/simplex/common/model/NtfManager.desktop.kt#L127):

- A message notification has the reply field when `chatActions` has `REPLY`, the platform is Linux and the notification service has the capability `inline-reply` (KDE Plasma). `REPLY` is allowed only in the preview mode `MESSAGE`, so the contact name and the message are shown as they are. Otherwise, and when the service cannot be reached, the notification is shown by `displayNotification` without actions, as on macOS and Windows.
- `displayNotificationWithReply()` ([line 140](../../common/src/desktopMain/kotlin/chat/simplex/common/model/NtfManager.desktop.kt#L140)) shows it with [DBusNotifications](#dbus-notifications) and adds it to `replyNtfs` by notification ID, with the bus name of the service, the user and the chat. `MARK_READ` has no button on desktop.
- `notificationServiceSignal()` ([line 167](../../common/src/desktopMain/kotlin/chat/simplex/common/model/NtfManager.desktop.kt#L167)) processes the signals of the service about the notifications in `replyNtfs`, and only when sent from the bus name of the service that shows the notification, as any program of the user session can send a signal to the app:
  - `NotificationReplied`: closes the notification and calls `replyAction`, which checks `chatActions` again. When the reply is not sent, a notification "Error sending message" is shown; the alert of a failed send is shown in the app as for a message sent from the chat.
  - `ActionInvoked` with `default` (a click on the notification): `openChatAction`.
  - `NotificationClosed`: removes it from `replyNtfs`.
- The cancel operations close these notifications of the chat, of the user, or all ([line 188](../../common/src/desktopMain/kotlin/chat/simplex/common/model/NtfManager.desktop.kt#L188)).

<a id="dbus-notifications"></a>

### DBusNotifications

[`DBusNotifications.kt`](../../common/src/desktopMain/kotlin/chat/simplex/common/platform/DBusNotifications.kt): a client of `org.freedesktop.Notifications` on the D-Bus session bus, written for the reply field, which TwoSlices does not support. It has no dependencies: the texts are sent over the unix socket of the bus (`DBUS_SESSION_BUS_ADDRESS`, or `$XDG_RUNTIME_DIR/bus`), not in arguments of a command.

- `connect` authenticates as the user (`AUTH EXTERNAL`), calls `Hello` and subscribes to the signals of the service; it returns `null` without a session bus at a unix socket path. A thread reads the messages: replies complete the calls (5 seconds timeout), signals of the service interface are passed to `onSignal` with the bus name of the sender.
- `capabilities`: `GetCapabilities`, once per connection.
- `notifyWithReply`: `Notify` with the actions `default` and `inline-reply` and the hints `x-kde-reply-placeholder-text` and `x-kde-reply-submit-button-text`; with the capability `body-markup` the text is escaped, so that a message is not shown as markup. Returns the notification ID and the bus name of the service.
- `closeNotification`: `CloseNotification`, without waiting for the reply.
- `DBusMessage`, `DBusWriter` and `DBusReader` encode and decode the messages: the header fields and the body types this service uses (strings, unsigned integers, arrays of strings; in calls also the hints). A message that cannot be decoded is ignored; the zero character is removed from strings, as the bus disconnects the sender of a string with it.

### notifyCallInvitation

[Line 30](../../common/src/desktopMain/kotlin/chat/simplex/common/model/NtfManager.desktop.kt#L30):

- Returns `false` if the SimpleX window is focused (in-app alert used instead).
- Creates a notification with Accept and Reject action buttons.
- Default click action opens the chat.

### OS-native fallbacks

[Line 274](../../common/src/desktopMain/kotlin/chat/simplex/common/model/NtfManager.desktop.kt#L274): The `displayNotification` private method dispatches based on `desktopPlatform`:

| Platform | Method |
|---|---|
| Linux | `notify-send` command with optional `-i` icon |
| Windows | `SystemTray` with `TrayIcon.displayMessage()` |
| macOS | `osascript -e 'display notification ...'` |

### Notification tracking

Previous notifications are tracked in `prevNtfs: ArrayList<Pair<Pair<Long, ChatId>, Slice>>` with a `Mutex` for thread safety. Cancel operations remove entries from this list.

---

## 5. Android Background Messaging

### 5.1 SimplexService.kt (734 lines)

[`SimplexService.kt`](../../android/src/main/java/chat/simplex/app/SimplexService.kt)

A foreground `Service` that keeps the app process alive for continuous message receiving. This is SimpleX's privacy-preserving alternative to push notifications.

**Service lifecycle:**

- `startService()` ([line 128](../../android/src/main/java/chat/simplex/app/SimplexService.kt#L128)): Waits for database migration, validates DB status, saves service state as STARTED. WakeLock acquisition is commented out -- the app relies on battery optimization whitelisting instead.
- `onDestroy()` ([line 87](../../android/src/main/java/chat/simplex/app/SimplexService.kt#L87)): Releases wakelocks, saves state as STOPPED, sends broadcast to `AutoRestartReceiver` if allowed.
- `onTaskRemoved()` ([line 211](../../android/src/main/java/chat/simplex/app/SimplexService.kt#L211)): Schedules restart via `AlarmManager` when the app is swiped from recents.

**Notification:**

- Channel: `SIMPLEX_SERVICE_NOTIFICATION` with `IMPORTANCE_LOW` and badge disabled ([line 165](../../android/src/main/java/chat/simplex/app/SimplexService.kt#L165)).
- Shows a persistent notification with a "Hide notification" action that opens channel settings.
- Service ID: `6789`.

**Restart mechanisms:**

| Receiver | Line | Trigger |
|---|---|---|
| `StartReceiver` | [L234](../../android/src/main/java/chat/simplex/app/SimplexService.kt#L234) | Device boot (`BOOT_COMPLETED`) |
| `AutoRestartReceiver` | [L253](../../android/src/main/java/chat/simplex/app/SimplexService.kt#L253) | Service destruction |
| `AppUpdateReceiver` | [L261](../../android/src/main/java/chat/simplex/app/SimplexService.kt#L261) | App update (`MY_PACKAGE_REPLACED`) |
| `ServiceStartWorker` | [L283](../../android/src/main/java/chat/simplex/app/SimplexService.kt#L283) | WorkManager one-time task |

**Battery optimization:**

- `isBackgroundAllowed()` ([line 681](../../android/src/main/java/chat/simplex/app/SimplexService.kt#L681)): Checks both `isIgnoringBatteryOptimizations` and `!isBackgroundRestricted`.
- `showBackgroundServiceNoticeIfNeeded()` ([line 430](../../android/src/main/java/chat/simplex/app/SimplexService.kt#L430)): Shows alerts guiding users to disable battery optimization or background restriction. Includes Xiaomi-specific guidance.
- `disableNotifications()` ([line 722](../../android/src/main/java/chat/simplex/app/SimplexService.kt#L722)): Switches mode to OFF, disables receivers, cancels workers.

### 5.2 MessagesFetcherWorker.kt (100 lines)

[`MessagesFetcherWorker.kt`](../../android/src/main/java/chat/simplex/app/MessagesFetcherWorker.kt)

A `CoroutineWorker` used in `PERIODIC` notification mode as an alternative to the persistent foreground service:

- `scheduleWork()` ([line 18](../../android/src/main/java/chat/simplex/app/MessagesFetcherWorker.kt#L18)): Schedules a `OneTimeWorkRequest` with a default 600-second (10 minute) initial delay and 60-second duration. Requires `NetworkType.CONNECTED` constraint.
- `doWork()` ([line 53](../../android/src/main/java/chat/simplex/app/MessagesFetcherWorker.kt#L53)): Skips if `SimplexService` is already running. Initializes chat controller if needed (self-destruct mode). Waits for DB migration. Runs for up to `durationSec` seconds, polling every 5 seconds until no messages have been received for 10 seconds (`WAIT_AFTER_LAST_MESSAGE`).
- Self-rescheduling: Always calls `reschedule()` at the end (creating a chain of one-time tasks that simulate periodic execution).

<a id="NotificationsMode"></a>

### 5.3 Notification modes

Defined in [`SimpleXAPI.kt`](../../common/src/commonMain/kotlin/chat/simplex/common/model/SimpleXAPI.kt#L7739):

```kotlin
enum class NotificationsMode {
  OFF,      // No background message fetching
  PERIODIC, // WorkManager periodic tasks (MessagesFetcherWorker)
  SERVICE;  // Persistent foreground service (SimplexService)
}
```

Default is `SERVICE`. The `requiresIgnoringBattery` property is an Android extension property (defined in `Extensions.kt`, not on the enum itself) whose value depends on the SDK version: `SERVICE` requires ignoring battery optimizations since SDK S (API 31), `PERIODIC` since SDK M (API 23).

---

## 6. Notification Privacy

Defined in [`ChatModel.kt`](../../common/src/commonMain/kotlin/chat/simplex/common/model/ChatModel.kt#L4823):

```kotlin
enum class NotificationPreviewMode {
  MESSAGE,  // Show sender name and message text
  CONTACT,  // Show sender name, generic "new message" text
  HIDDEN;   // Show "Somebody" as sender, generic "new message" text
}
```

Privacy mode affects:
- **Notification title**: `HIDDEN` uses `"Somebody"` instead of contact name.
- **Notification content**: Only `MESSAGE` mode shows actual message text.
- **Reaction notifications**: Only `MESSAGE` mode shows the emoji and the text of the message; the other modes show "new reaction".
- **Large icon**: `HIDDEN` uses the app icon instead of the contact's profile image.
- **Call notifications**: `HIDDEN` hides the caller's name and profile image.

Both Android and Desktop implementations check `appPreferences.notificationPreviewMode.get()` before constructing notification content.

---

## 7. Source Files

| File | Path | Lines | Description |
|---|---|---|---|
| `NtfManager.kt` | [`common/src/commonMain/.../platform/NtfManager.kt`](../../common/src/commonMain/kotlin/chat/simplex/common/platform/NtfManager.kt) | 139 | Abstract notification manager with shared logic |
| `NtfManager.android.kt` | [`android/src/main/java/.../model/NtfManager.android.kt`](../../android/src/main/java/chat/simplex/app/model/NtfManager.android.kt) | 331 | Android notification channels, groups, call intents |
| `NtfManager.desktop.kt` | [`common/src/desktopMain/.../model/NtfManager.desktop.kt`](../../common/src/desktopMain/kotlin/chat/simplex/common/model/NtfManager.desktop.kt) | 305 | Desktop notifications via TwoSlices/OS-native, and via `DBusNotifications` for the reply field on Linux |
| `DBusNotifications.kt` | [`common/src/desktopMain/.../platform/DBusNotifications.kt`](../../common/src/desktopMain/kotlin/chat/simplex/common/platform/DBusNotifications.kt) | 418 | Client of the Linux notification service on the D-Bus session bus |
| `SimplexService.kt` | [`android/src/main/java/.../SimplexService.kt`](../../android/src/main/java/chat/simplex/app/SimplexService.kt) | 734 | Android foreground service for background messaging |
| `MessagesFetcherWorker.kt` | [`android/src/main/java/.../MessagesFetcherWorker.kt`](../../android/src/main/java/chat/simplex/app/MessagesFetcherWorker.kt) | 100 | WorkManager periodic message fetcher |
| `ChatModel.kt` | [`common/src/commonMain/.../model/ChatModel.kt`](../../common/src/commonMain/kotlin/chat/simplex/common/model/ChatModel.kt) | -- | `NotificationPreviewMode` enum (L4823) |
| `SimpleXAPI.kt` | [`common/src/commonMain/.../model/SimpleXAPI.kt`](../../common/src/commonMain/kotlin/chat/simplex/common/model/SimpleXAPI.kt) | -- | `NotificationsMode` enum (L7739) |
