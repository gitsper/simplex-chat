{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Pairing with the other devices of the user (floating endpoints).
--
-- One device makes a one-time invitation and shows it; the other device uses it. The link has no name of a device.
-- When the devices are connected, each shows a code. The user compares the codes and confirms on both devices.
-- Only then the device takes part in the leases of the connections: a device that got the link in another way
-- shows a different code and is not confirmed.
module Simplex.Chat.Devices
  ( addDevice,
    connectDevice,
    verifyDevice,
    listDevices,
    processDeviceMessage,
  )
where

import Control.Monad
import qualified Data.Aeson as J
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.Int (Int64)
import Data.Text (Text)
import Simplex.Chat.Controller
import Simplex.Chat.Devices.Store
import Simplex.Chat.Devices.Types
import Simplex.Chat.Types
import Simplex.Messaging.Agent
import Simplex.Messaging.Agent.Protocol
import Simplex.Messaging.Client (NetworkRequestMode)
import Simplex.Messaging.Crypto.Ratchet (pattern IKPQOn, pattern PQSupportOn)
#if defined(dbPostgres)
import Simplex.Messaging.Agent.Client (AgentClient)
import Simplex.Messaging.Crypto.Ratchet (PQEncryption, pattern PQEncOn)
#endif
import Simplex.Messaging.Protocol (MsgFlags (..))

#if defined(dbPostgres)
-- The agent has no device connections with a PostgreSQL database: the commands fail in checkSupported before these.
prepareDeviceConnection :: AgentClient -> ConnId -> AE ()
prepareDeviceConnection _ _ = pure ()

setDeviceConnection :: AgentClient -> ConnId -> AE ()
setDeviceConnection _ _ = pure ()

sendDeviceMessage :: AgentClient -> ConnId -> MsgFlags -> MsgBody -> AE (AgentMsgId, PQEncryption)
sendDeviceMessage c connId = sendMessage c connId PQEncOn
#endif

checkSupported :: CM ()
checkSupported = unless devicesSupported $ throwCmdError "devices are not supported with this database"

-- | Makes the one-time invitation for another device of the user.
addDevice :: NetworkRequestMode -> User -> CM ChatResponse
addDevice nm user = do
  checkSupported
  subMode <- chatReadVar subscriptionMode
  (acId, CCLink cReq _) <- withAgent $ \a -> createConnection a nm (aUserId user) True False SCMInvitation Nothing Nothing IKPQOn True subMode
  -- the agent must know that this is a device connection before a message can come
  withAgent (`prepareDeviceConnection` acId)
  device <- withStore' $ \db -> createDevice db user (AgentConnId acId) DSInvited
  pure $ CRDeviceInvitation user device cReq

-- | Connects to another device of the user via its invitation.
connectDevice :: NetworkRequestMode -> User -> ConnReqInvitation -> CM ChatResponse
connectDevice nm user cReq = do
  checkSupported
  subMode <- chatReadVar subscriptionMode
  (acId, _) <- withAgent $ \a -> prepareConnectionToJoin a (aUserId user) True cReq PQSupportOn
  withAgent (`prepareDeviceConnection` acId)
  device <- withStore' $ \db -> createDevice db user (AgentConnId acId) DSJoined
  info <- ownDeviceInfo
  void $ withAgent $ \a -> joinConnection a nm (aUserId user) acId True cReq info PQSupportOn subMode
  pure $ CRDeviceConnecting user device

-- | Without the code it shows the code of the device. With the code that the other device shows, it confirms the device.
verifyDevice :: User -> Int64 -> Maybe Text -> CM ChatResponse
verifyDevice user dId code_ = do
  checkSupported
  device@Device {agentConnId = AgentConnId acId, deviceStatus = status} <- withStore $ \db -> getDevice db user dId
  when (status == DSInvited || status == DSJoined) $ throwCmdError "the device is not connected"
  code <- deviceCode acId
  case code_ of
    Just code' | sameVerificationCode code' code -> do
      void $ withStore' $ \db -> setDeviceLocalVerified db device True
      void $ withAgent $ \a -> sendDeviceMessage a acId MsgFlags {notification = False} $ LB.toStrict $ J.encode DCMVerified
      device' <- activateDevice user dId
      pure $ CRDeviceVerified user device' True code
    _ -> pure $ CRDeviceVerified user device False code

listDevices :: User -> CM ChatResponse
listDevices user = do
  checkSupported
  CRDevices user <$> withStore' (`getUserDevices` user)

deviceCode :: ConnId -> CM Text
deviceCode acId = verificationCode . codeAD <$> withAgent (`getConnectionVerifyCodes` acId)

ownDeviceInfo :: CM ConnInfo
ownDeviceInfo = do
  name <- chatReadVar localDeviceName
  pure $ LB.toStrict $ J.encode DeviceInfo {name}

-- The device takes part in the leases when the user confirmed the code on both devices.
-- The command and the message of the other device can come at the same time: each records its confirmation and
-- then reads the device again here, so the later of the two sees both.
activateDevice :: User -> Int64 -> CM Device
activateDevice user dId = do
  device@Device {agentConnId = AgentConnId acId, deviceStatus = status, localVerified, peerVerified} <- withStore $ \db -> getDevice db user dId
  if status == DSConnected && localVerified && peerVerified
    then do
      withAgent (`setDeviceConnection` acId)
      device' <- withStore' $ \db -> updateDeviceStatus db device DSActive
      toView $ CEvtDeviceActive user device'
      pure device'
    else pure device

-- | Processes the event of the agent for the connection to another device of the user.
processDeviceMessage :: User -> Device -> AEvent 'AEConn -> CM ()
processDeviceMessage user device@Device {deviceId = dId, agentConnId = AgentConnId acId} = \case
  -- the device that made the invitation gets the information of the device that used it, and accepts it
  CONF confId _pqSupport _srvs connInfo -> do
    saveDeviceInfo connInfo
    info <- ownDeviceInfo
    withAgent $ \a -> allowConnectionAsync a "" acId confId info
  INFO _pqSupport connInfo -> saveDeviceInfo connInfo
  CON _pqEnc -> do
    device' <- withStore' $ \db -> updateDeviceStatus db device DSConnected
    code <- deviceCode acId
    toView $ CEvtDeviceConnected user device' code
  MSG MsgMeta {recipient = (msgId, _)} _msgFlags msgBody -> do
    case J.eitherDecodeStrict' msgBody of
      Right DCMVerified -> do
        void $ withStore' $ \db -> setDevicePeerVerified db device True
        void $ activateDevice user dId
      -- a message of a newer version: it is acknowledged and ignored
      Right (DCMUnknown _) -> pure ()
      Left _ -> pure ()
    withAgent $ \a -> ackMessageAsync a "" acId msgId Nothing
  ERR e -> eToView $ ChatErrorAgent e (AgentConnId acId) Nothing
  _ -> pure ()
  where
    saveDeviceInfo connInfo = case J.eitherDecodeStrict' connInfo of
      Right DeviceInfo {name} -> void $ withStore' $ \db -> setDeviceName db device name
      Left _ -> pure ()
