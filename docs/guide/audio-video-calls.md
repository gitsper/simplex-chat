---
title: Audio & video calls
---
# Audio and Video Calls

SimpleX Chat allows you to make end-to-end encrypted audio and video calls with your contacts via WebRTC. Note: Group calls are not supported at this time.

A call is end-to-end encrypted when both devices support it, and the call
screen shows its encryption status.

## Making and accepting the calls

### How to make an audio call

1. Tap on a contact.
2. Tap on the phone icon to the right of your contact's name in the chat toolbar,
   and choose **Audio call**. The chat toolbar is at the top of the screen on
   iOS, and at the bottom on Android and desktop by default.

The phone icon is shown when the contact is connected and the **Audio/video
calls** preference allows calls with this contact. Calls are allowed by default.

### How to make a video call

1. Tap on a contact.
2. Tap on the phone icon to the right of your contact's name.
3. Choose **Video call**.

### Accepting the calls

When there is an incoming call you have three options:

- accept: to connect the call
- reject: to reject the call, _without_ notifying the caller.
- ignore: to temporarily dismiss the call, but in a way that it can be accepted
  later, if the caller is still waiting, via the **Answer call** message in the
  conversation with this contact.

There is no time limit that the call invitation can remain active - as long as the caller is still waiting, you can accept the call any time later.

The call can be accepted from the lock screen, both on Android (it needs to be enabled via options) and on iOS (by default, using native iOS call interface that can be disabled).

### Calls on lock screen on Android

SimpleX Chat shows an incoming call on your device's lock screen by default. However, you can change this behavior in the app settings menu.

1. Open the app settings menu.
2. Tap **Audio & video calls**.
3. On the **Calls on lock screen** drop-down list, choose from the following three options:
   - Disable - the call will show as a notification.
   - Show - the call will show on the lock screen, you need to unlock the device and the app to accept it.
   - Accept - the call can be accepted and rejected directly from the lock screen, without opening the app.

**Please note**: some Android systems/devices prohibit full screen views on lock screen - in this case the call will show as a usual notification.

### Phone calls, headsets, cars and watches on Android

Android knows about SimpleX Chat calls, as it does about phone calls:
- when you answer a phone call during a SimpleX Chat call, the SimpleX Chat call ends;
- you can answer and end calls with the buttons of a Bluetooth headset, a car or a watch. On a locked device a call is accepted this way only when **Calls on lock screen** is set to **Accept**.

When you answer this way with the phone locked or SimpleX Chat in background, the call starts without the call screen and with your camera off, also for a video call, so the phone can stay in your pocket. To see the video or turn on your camera, open the call from SimpleX Chat.

The name of the contact shown by the device follows the notification preview setting, and the calls are not added to the phone's call history.

### Calls on lock screen on iOS

By default, SimpleX Chat uses native iOS call interface, where allowed, to show incoming calls on the lock screen. You can disable it:

1. Open the app settings menu.
2. Tap **Audio & video calls**.
3. Toggle the **Use iOS call interface** switch off.

**Please note**: iOS call interface allows accepting the calls without unlocking the device and the app. If this is undesirable, please disable it – the calls will show as notifications in this case.

### During a call

On iOS and Android, the buttons on the call screen turn the microphone and the
camera on and off, switch the speaker, flip the camera and end the call. To use
the app during a call, tap the back button on the call screen. Tap the green bar
at the top of the app to return to the call.

On Android, the screen turns off when you hold the phone to your ear in audio
calls. In video calls it stays on.

On desktop, the call opens in a tab of your default web browser. Closing the tab
ends the call. The video of your contact is shown whole; click it to fill the
window with it, cutting off its edges, and click it again to show it whole.

With [Developer tools](./app-settings.md#developer-tools) enabled, Android and
desktop apps show the technical statistics of the call: the network path
(direct, or via a relay server, and its protocol) with the round-trip time, then
the sent (↑) and received (↓) audio and video with codec, resolution, frame rate,
bitrate and packet loss. On Android, tap the call status to show or hide them; on
desktop, they are shown under the call status, and clicking it hides or shows them.

## Advanced call settings

### WebRTC ICE servers

SimpleX Chat uses a preset relay server to hide your IP address from your contacts by default, but it can also observe the duration of your calls. If you don't want that, you can configure and use your self-hosted WebRTC relay servers instead for further control of your calls.

1. Open the app settings menu.
2. Tap **Audio & video calls**.
3. Tap **WebRTC ICE servers**.
4. Toggle the **Configure ICE servers** switch on.
5. Enter your ICE server addresses (one per line).
6. Tap **Save**.

To check the servers, tap **Test servers** (Android and desktop apps). The app contacts each server from your
device, and for TURN servers it creates a relay with your user name and password, then frees it. Each server shows
whether it works, or why it does not: wrong password, no response (the port is wrong or your network blocks this
transport), TLS error or server error. Nothing is sent to your contacts.

**Please note**: the configuration of WebRTC ICE servers is saved with the other
app settings in the exported chat database, and it is restored when you import
the database or migrate to another device.

### Always use relay

Audio and video calls on SimpleX Chat are routed via a TURN relay server by default. Optionally you can disable this and use peer-to-peer (P2P) instead, when it is supported by your network. However, your IP address will be known to your contacts.

1. Open the app settings menu.
2. Tap **Audio & video calls**.
3. Toggle the **Always use relay** switch on to use a relay server or off for P2P.

**Please note**: disabling this option allows P2P calls, but it does not prohibit
the use of TURN relays – in case your network providers block P2P connections,
the call will still use relays if they are available. To prohibit the use of
relays you need to change WebRTC ICE server configuration to only include STUN
servers, for example:

```
stuns:stun.simplex.im:443
stun:stun.simplex.im:443
```
