/**
  * D-LAN - A decentralized LAN file sharing software.
  * Copyright (C) 2010-2012 Greg Burri <greg.burri@gmail.com>
  *
  * This program is free software: you can redistribute it and/or modify
  * it under the terms of the GNU General Public License as published by
  * the Free Software Foundation, either version 3 of the License, or
  * (at your option) any later version.
  *
  * This program is distributed in the hope that it will be useful,
  * but WITHOUT ANY WARRANTY; without even the implied warranty of
  * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
  * GNU General Public License for more details.
  *
  * You should have received a copy of the GNU General Public License
  * along with this program.  If not, see <http://www.gnu.org/licenses/>.
  */

#include <priv/RemoteConnection.h>
using namespace RCM;

#include <limits>
#include <chrono>

#include <QCoreApplication>
#include <QDateTime>
#include <QFutureWatcher>
#include <QNetworkInterface>
#include <QRandomGenerator64>
#include <QFileInfo>
#include <QSet>
#include <QHash>
#include <QSslSocket>

#include <Common/Settings.h>
#include <Common/Network/InterfacePolicy.h>
#include <Common/Network/RemoteControlAuthentication.h>
#include <Common/ProtoHelper.h>
#include <Common/Constants.h>
#include <Common/Hash.h>
#include <Common/SaltedPassword.h>
#include <Common/SharedEntry.h>
#include <Common/Global.h>
#include <Common/StringUtils.h>
#include <Core/FileManager/IChunk.h>
#include <Core/FileManager/Exceptions.h>
#include <Core/PeerManager/IPeer.h>
#include <Core/DownloadManager/IDownload.h>
#include <Core/UploadManager/IChunksUploader.h>

#include <priv/Log.h>
#include <priv/UploadProgress.h>
#include <priv/LocalBrowse.h>

namespace RCA = Common::RemoteControlAuthentication;

namespace
{
   // Keep aligned with Common.Entry in common.proto. GUI state omits chunks;
   // copying fields directly avoids allocating every hash only to discard it.
   void copyEntryMetadata(const Protos::Common::Entry& source, Protos::Common::Entry* destination)
   {
      destination->Clear();
      destination->set_type(source.type());
      destination->set_path(source.path());
      destination->set_name(source.name());
      destination->set_size(source.size());
      destination->set_hidden(source.hidden());
      destination->set_exists(source.exists());
      destination->set_is_empty(source.is_empty());
      if (source.has_shared_entry())
         destination->mutable_shared_entry()->CopyFrom(source.shared_entry());
      destination->GetReflection()->MutableUnknownFields(destination)->MergeFrom(
         source.GetReflection()->GetUnknownFields(source));
   }

   template <typename T>
   QList<quint64> toList(const google::protobuf::RepeatedField<T>& values)
   {
      return QList<quint64>(values.begin(), values.end());
   }
}

void RemoteConnection::Logger::logDebug(const QString& message)
{
   L_DEBU(message);
}

void RemoteConnection::Logger::logError(const QString& message)
{
   L_WARN(message);
}

RemoteConnection::RemoteConnection(
   QSharedPointer<FM::IFileManager> fileManager,
   QSharedPointer<PM::IPeerManager> peerManager,
   QSharedPointer<UM::IUploadManager> uploadManager,
   QSharedPointer<DM::IDownloadManager> downloadManager,
   QSharedPointer<NL::INetworkListener> networkListener,
   QSharedPointer<CS::IChatSystem> chatSystem,
   QTcpSocket* socket,
   bool localTrusted
) :
   MessageSocket(new RemoteConnection::Logger(), socket, peerManager->getSelf()->getID()),
   fileManager(fileManager),
   peerManager(peerManager),
   uploadManager(uploadManager),
   downloadManager(downloadManager),
   networkListener(networkListener),
   chatSystem(chatSystem),
   waitForStateResult(false),
   localTrusted(localTrusted),
   saltChallenge(0)
{
   L_DEBU(QString("New RemoteConnection from %1").arg(socket->peerAddress().toString()));

   this->refreshAllInterfaces();

   this->sendLogMessagesTimer.setInterval(SETTINGS.get<quint32>("delay_before_sending_log_messages"));
   this->sendLogMessagesTimer.setSingleShot(true);
   connect(&this->sendLogMessagesTimer, &QTimer::timeout, this, &RemoteConnection::sendLogMessages);

   this->timerRefresh.setInterval(SETTINGS.get<quint32>("remote_refresh_rate"));
   this->timerRefresh.setSingleShot(true);
   connect(&this->timerRefresh, &QTimer::timeout, this, &RemoteConnection::refresh);

   this->timerCloseSocket.setInterval(MAX_DELAY_WAITING_AUTH_RES);
   this->timerCloseSocket.setSingleShot(true);
   connect(&this->timerCloseSocket, &QTimer::timeout, this, &RemoteConnection::close);

   connect(this->chatSystem.data(), &CS::IChatSystem::newMessages, this, &RemoteConnection::newChatMessages);

   this->loggerHook = LM::Builder::newLoggerHook(LM::SV_FATAL_ERROR | LM::SV_ERROR | LM::SV_END_USER | LM::SV_WARNING);

   // A meta type only has to be registered once for the whole application.
   static const int entryMetaType = qRegisterMetaType<QSharedPointer<LM::IEntry>>("QSharedPointer<LM::IEntry>");
   Q_UNUSED(entryMetaType)

   connect(this->loggerHook.data(), &LM::ILoggerHook::newLogEntry, this, &RemoteConnection::newLogEntry, Qt::QueuedConnection);
}

RemoteConnection::~RemoteConnection()
{
   L_DEBU(QString("RemoteConnection[%1] deleted").arg(this->num));
   emit deleted(this);
}

Common::SaltedPassword RemoteConnection::remotePassword()
{
   return Common::SaltedPassword::fromStr(SETTINGS.get<QString>("remote_password"));
}

void RemoteConnection::startListening()
{
   if (this->started)
      return;
   this->started = true;

   if (!this->isConnected())
   {
      this->onDisconnected();
      return;
   }

   Common::MessageSocket::startListening();
}

void RemoteConnection::onStartListening()
{
   // Sending is now enabled, but no buffered message has been dispatched yet.
   this->askForAuthentication();
}

void RemoteConnection::send(Common::MessageHeader::MessageType type, const google::protobuf::Message& message)
{
   if (!this->canBeSent(type))
      return;

   Common::MessageSocket::send(type, message);
}

void RemoteConnection::send(Common::MessageHeader::MessageType type)
{
   if (!this->canBeSent(type))
      return;

   Common::MessageSocket::send(type);
}

/**
  * As defined when the connection has been accepted: it stays valid once disconnected and doesn't enumerate the network interfaces.
  */
bool RemoteConnection::isLocal() const
{
   return this->localTrusted;
}

bool RemoteConnection::isAuthorized() const
{
   // Local clients retain their trusted access while completing the handshake.
   return this->authenticationState != AuthenticationState::Refused &&
      (this->localTrusted || this->authenticationState == AuthenticationState::Authenticated);
}

// Without access, only handshake messages may be sent.
bool RemoteConnection::canBeSent(Common::MessageHeader::MessageType type) const
{
   return
      this->isAuthorized() ||
      type == Common::MessageHeader::GUI_ASK_FOR_AUTHENTICATION ||
      type == Common::MessageHeader::GUI_AUTHENTICATION_RESULT;
}

/**
  * Send a the current state to the client.
  */
void RemoteConnection::refresh()
{
   if (this->waitForStateResult)
      return;

   // A state message is silently dropped by 'send(..)' if the connection isn't authenticated or no
   // longer listened. Building it would be a waste and, above all, 'waitForStateResult' would stay
   // set forever: the acknowledgment of a message which has never been sent would never come.
   if (!this->isAuthorized() || !this->isListening())
      return;

   // The last sample sent was the current second, its value may have changed since: it's sent again.
   // Both managers have the same sample numbers, but a new second may have started between the two calls:
   // only the samples known by both are sent, the newer one will be sent with the next state.
   const auto [downloadRates, lastDownloadSample] = this->downloadManager->getDownloadRatesFrom(this->lastTransferRateSampleSent);
   const auto [uploadRates, lastUploadSample] = this->uploadManager->getUploadRatesFrom(this->lastTransferRateSampleSent);
   const quint64 firstDownloadSample = lastDownloadSample + 1 - static_cast<quint64>(downloadRates.size());
   const quint64 firstUploadSample = lastUploadSample + 1 - static_cast<quint64>(uploadRates.size());
   const quint64 firstSample = std::max(firstDownloadSample, firstUploadSample);
   const quint64 lastSample = std::min(lastDownloadSample, lastUploadSample);
   const bool hasRates = firstSample <= lastSample; // Always the case with the real managers.

   const quint64 currentDownloadRate = hasRates ? downloadRates[lastSample - firstDownloadSample] : 0;
   const quint64 currentUploadRate = hasRates ? uploadRates[lastSample - firstUploadSample] : 0;

   Protos::GUI::State state;

   state.set_password_defined(!remotePassword().isNull());

   // Ourself
   PM::IPeer* selfPeer = this->peerManager->getSelf();
   Protos::GUI::State::Peer* self = state.add_peers();
   self->mutable_peer_id()->set_hash(selfPeer->getID().getData(), Common::Hash::HASH_SIZE);
   self->set_sharing_amount(this->fileManager->getAmount());
   self->set_download_rate(currentDownloadRate);
   self->set_upload_rate(currentUploadRate);
   self->set_nick(selfPeer->getNick().toStdString());
   self->set_core_version(Common::Global::getVersionFull().toStdString());

   // Peers.
   const QList<PM::IPeer*> peers = this->peerManager->getPeers();
   for (PM::IPeer* peer : peers)
   {
      Protos::GUI::State::Peer* protoPeer = state.add_peers();
      protoPeer->mutable_peer_id()->set_hash(peer->getID().getData(), Common::Hash::HASH_SIZE);
      protoPeer->set_nick(peer->getNick().toStdString());

      const QString coreVersion = peer->getCoreVersion();
      if (!coreVersion.isNull())
         protoPeer->set_core_version(coreVersion.toStdString());

      protoPeer->set_sharing_amount(peer->getSharingAmount());
      protoPeer->set_download_rate(peer->getDownloadRate());
      protoPeer->set_upload_rate(peer->getUploadRate());

      const QHostAddress peerIP = peer->getIP();
      if (!peerIP.isNull())
         Common::ProtoHelper::setIP(*protoPeer->mutable_ip(), peerIP);

      const quint32 protocolVersion = peer->getProtocolVersion();
      protoPeer->set_status(
         protocolVersion == Common::Constants::PROTOCOL_VERSION ? Protos::GUI::State::Peer::OK :
         (protocolVersion < Common::Constants::PROTOCOL_VERSION ? Protos::GUI::State::Peer::VERSION_OUTDATED : Protos::GUI::State::Peer::MORE_RECENT_VERSION)
      );
   }

   // Downloads.
   const QList<DM::IDownload*> downloads = this->downloadManager->getDownloads();
   for (DM::IDownload* download : downloads)
   {
      Protos::GUI::State_Download* protoDownload = state.add_downloads();
      protoDownload->set_id(download->getID());
      copyEntryMetadata(download->getLocalEntry(), protoDownload->mutable_local_entry());
      protoDownload->set_status(download->getStatus());
      protoDownload->set_downloaded_bytes(download->getDownloadedBytes());

      PM::IPeer* peerSource = download->getPeerSource();
      // The first hash must be the source.
      protoDownload->add_peer_ids()->set_hash(peerSource->getID().getData(), Common::Hash::HASH_SIZE);
      const QSet<PM::IPeer*> downloadPeers = download->getPeers();
      for (PM::IPeer* peer : downloadPeers)
         if (peer != peerSource)
            protoDownload->add_peer_ids()->set_hash(peer->getID().getData(), Common::Hash::HASH_SIZE);

      if (!peerSource->getNick().isNull())
         protoDownload->set_peer_source_nick(peerSource->getNick().toStdString());
   }

   // Uploads. A peer may download several chunks of the same file at the same time, only one upload
   // is shown for them, its progress is the one of the most advanced chunk.
   QHash<std::pair<Common::Hash, Protos::Common::Entry>, int> addedFiles; // The value is the index in 'state.uploads()'.
   for (UM::IChunksUploader* chunksUploader : this->uploadManager->getChunksUploaders())
   {
      for (const auto& chunk : chunksUploader->getChunks())
      {
         Protos::Common::Entry entry;
         if (!chunk.getChunk()->populateEntry(&entry, false))
            continue;

         const int progress = uploadProgress(entry.size(), chunk.getFileBytesOwnedByPeer(), chunk.getOffset());

         const auto key = std::make_pair(chunksUploader->getPeerID(), entry);
         const auto i = addedFiles.constFind(key);

         if (i == addedFiles.constEnd())
         {
            Protos::GUI::State_Upload* protoUpload = state.add_uploads();
            protoUpload->mutable_file()->CopyFrom(entry);
            protoUpload->set_id(chunksUploader->getID());
            protoUpload->set_progress(progress);
            protoUpload->mutable_peer_id()->set_hash(key.first.getData(), Common::Hash::HASH_SIZE);

            addedFiles.insert(key, state.uploads_size() - 1);
         }
         else
         {
            // 'add_uploads()' may move the previously added elements, thus the index and not a pointer.
            Protos::GUI::State_Upload* protoUpload = state.mutable_uploads(*i);
            if (progress > protoUpload->progress())
               protoUpload->set_progress(progress);
         }
      }
   }

   // Shared entries.
   const QList<Common::SharedEntry> sharedEntries = this->fileManager->getSharedEntries();
   for (const Common::SharedEntry& sharedEntry : sharedEntries)
   {
      Protos::GUI::State::SharedEntry* sharedEntryProto = state.add_shared_entries();
      sharedEntryProto->mutable_entry()->set_path(sharedEntry.path.toString().toStdString());
      sharedEntryProto->mutable_entry()->set_shared_name(sharedEntry.name.toStdString());
      sharedEntryProto->set_size(sharedEntry.size);
      sharedEntryProto->set_free_space(sharedEntry.freeSpace);
      sharedEntryProto->mutable_entry()->mutable_id()->set_hash(sharedEntry.ID.getData(), Common::Hash::HASH_SIZE);
   }

   // Ignored extensions.
   Protos::GUI::IgnoredExtensions* ignoredExtensions = state.mutable_ignored_extensions();
   ignoredExtensions->set_enabled(SETTINGS.get<bool>("ignored_extensions_enabled"));
   for (const QString& extension : SETTINGS.getRepeated<QString>("ignored_extensions"))
      ignoredExtensions->add_extensions(extension.toStdString());

   // Stats.
   Protos::GUI::State_Stats* stats = state.mutable_stats();
   // Warning: IFileManager::CacheStatus and Protos::GUI::State_Stats_CacheStatus must be compatible.
   stats->set_cache_status(static_cast<Protos::GUI::State::Stats::CacheStatus>(this->fileManager->getCacheStatus()));
   stats->set_progress(this->fileManager->getProgress());

   if (hasRates)
   {
      for (quint64 n = firstSample; n <= lastSample; n++)
      {
         Protos::GUI::State::TransferRates* rates = stats->add_transfer_rates();
         rates->set_download_rate(downloadRates[n - firstDownloadSample]);
         rates->set_upload_rate(uploadRates[n - firstUploadSample]);
      }
      this->lastTransferRateSampleSent = lastSample;
   }
   stats->set_last_transfer_rate_sample_number(this->lastTransferRateSampleSent);

   // Network interfaces.
   const QString& addressToListenStr = SETTINGS.get<QString>("listen_address");
   if (addressToListenStr.isEmpty())
      state.set_listen_any(static_cast<Protos::Common::Interface::Address::Protocol>(SETTINGS.get<quint32>("listen_any")));
   for (const QNetworkInterface& interface : std::as_const(this->interfaces))
   {
      const QNetworkInterface::InterfaceFlags flags = interface.flags();
      if (!interface.isValid() || !flags.testFlag(QNetworkInterface::CanMulticast) || flags.testFlag(QNetworkInterface::IsLoopBack))
         continue;

      const Common::InterfaceKind kind = Common::getInterfaceKind(interface);
      const QList<QNetworkAddressEntry> addresses = interface.addressEntries();
      if (kind == Common::InterfaceKind::Auxiliary || addresses.isEmpty())
         continue;

      Protos::Common::Interface* interfaceMess = state.add_interfaces();
      interfaceMess->set_id(interface.index() == 0 ? Common::StringUtils::hashStringToInt(interface.name()) : interface.index());
      interfaceMess->set_name(interface.humanReadableName().toStdString());
      interfaceMess->set_is_tunnel(kind == Common::InterfaceKind::Tunnel);
      interfaceMess->set_is_up(flags.testFlag(QNetworkInterface::IsUp) && flags.testFlag(QNetworkInterface::IsRunning));
      for (const QNetworkAddressEntry& addressEntry : addresses)
      {
         const QHostAddress address = addressEntry.ip();
         // Include the IPv6 scope: different tunnels can share the same link-local IP.
         const QString addressStr = address.toString();
         Protos::Common::Interface::Address* addressMess = interfaceMess->add_addresses();
         addressMess->set_address(addressStr.toStdString());
         addressMess->set_protocol(address.protocol() == QAbstractSocket::IPv6Protocol ? Protos::Common::Interface::Address::IPv6 : Protos::Common::Interface::Address::IPv4);
         addressMess->set_listened(addressStr == addressToListenStr);
      }
   }

   // Chat rooms.
   const QList<CS::IChatSystem::ChatRoom> rooms = this->chatSystem->getRooms();
   for (const CS::IChatSystem::ChatRoom& room : rooms)
   {
      Protos::GUI::State::Room* roomMess = state.add_rooms();

      roomMess->set_name(room.name.toStdString());
      for (PM::IPeer* peer : room.peers)
         roomMess->add_peer_ids()->set_hash(peer->getID().getData(), Common::Hash::HASH_SIZE);
      roomMess->set_joined(room.joined);
   }

   this->waitForStateResult = true;
   this->send(Common::MessageHeader::GUI_STATE, state);
}

void RemoteConnection::newChatMessages(const Protos::Common::ChatMessages& messages)
{
   this->send(Common::MessageHeader::GUI_EVENT_CHAT_MESSAGES, messages);
}

void RemoteConnection::searchFound(const Protos::Common::FindResult& result)
{
   this->send(Common::MessageHeader::GUI_SEARCH_RESULT, result);
}

void RemoteConnection::newLogEntry(QSharedPointer<LM::IEntry> entry)
{
   Protos::GUI::EventLogMessages::EventLogMessage* eventLogMessage = this->eventLogMessages.add_messages();
   eventLogMessage->set_time(entry->getDate().toMSecsSinceEpoch());
   eventLogMessage->set_message(entry->getMessage().toStdString());
   eventLogMessage->set_severity(static_cast<Protos::GUI::EventLogMessages::EventLogMessage::Severity>(entry->getSeverity()));

   if (!this->sendLogMessagesTimer.isActive())
      this->sendLogMessagesTimer.start();
}

void RemoteConnection::sendLogMessages()
{
   this->send(Common::MessageHeader::GUI_EVENT_LOG_MESSAGES, this->eventLogMessages);
   this->eventLogMessages.Clear();
}

void RemoteConnection::askForAuthentication()
{
   const auto password = remotePassword();

   Protos::GUI::AskForAuthentication askForAuthenticationMessage;
   askForAuthenticationMessage.set_protocol_version(RCA::PROTOCOL_VERSION);
   askForAuthenticationMessage.set_salt(password.salt);
   if (!password.isNull())
   {
      Protos::GUI::PasswordKdf* kdf = askForAuthenticationMessage.mutable_kdf();
      kdf->set_salt(password.kdfSalt.toStdString());
      kdf->set_memory(password.kdfMemory);
      kdf->set_iterations(password.kdfIterations);
   }

   // From the system's cryptographically secure generator: 'global()' is a Mersenne Twister, a client could
   // predict the next challenges from the ones it has received.
   do
      this->saltChallenge = QRandomGenerator64::system()->generate64();
   while (this->saltChallenge == 0); // Never accept a response using the initial challenge value.
   askForAuthenticationMessage.set_salt_challenge(this->saltChallenge);

   this->timerCloseSocket.start();
   this->send(Common::MessageHeader::GUI_ASK_FOR_AUTHENTICATION, askForAuthenticationMessage);
}

/**
  * The certificate of a remote connection, see 'Protos.GUI.AskForAuthentication'.
  */
QByteArray RemoteConnection::channelBinding() const
{
   const auto* ssl = qobject_cast<const QSslSocket*>(this->socket);
   return ssl && ssl->isEncrypted() ? RCA::channelBinding(ssl->localCertificate()) : QByteArray();
}

/**
  * The answer is delayed to slow down password guessing, the connection stays mute until then.
  */
void RemoteConnection::refuseAuthentication(Protos::GUI::AuthenticationResult::Status status)
{
   this->authenticationState = AuthenticationState::Refused;
   QTimer::singleShot(SETTINGS.get<quint32>("delay_gui_connection_fail"), this, [this, status] {
      Protos::GUI::AuthenticationResult authResultMessage;
      authResultMessage.set_status(status);
      this->send(Common::MessageHeader::GUI_AUTHENTICATION_RESULT, authResultMessage);
      this->close();
   });
}

void RemoteConnection::getEntriesResult(const PM::IGetEntriesResult* getEntriesResult, quint64 tag, const Protos::Core::GetEntriesResult& entries)
{
   Protos::GUI::BrowseResult result;
   for (const auto& entriesResult : entries.results())
   {
      Protos::Common::Entries* resultEntries = result.add_entries();
      if (entriesResult.has_entries())
         resultEntries->CopyFrom(entriesResult.entries());
   }

   result.set_tag(tag);
   this->send(Common::MessageHeader::GUI_BROWSE_RESULT, result);

   this->removeGetEntriesResult(getEntriesResult);
}

void RemoteConnection::removeGetEntriesResult(const PM::IGetEntriesResult* getEntriesResult)
{
   this->getEntriesResults.removeIf([getEntriesResult](const QSharedPointer<PM::IGetEntriesResult>& result) {
      return result.data() == getEntriesResult;
   });
}

/**
  * We send all the last received messages to the GUI (history).
  */
void RemoteConnection::sendLastChatMessages()
{
   {
      Protos::Common::ChatMessages chatMessages;
      this->chatSystem->getLastChatMessages(chatMessages);
      this->send(Common::MessageHeader::GUI_EVENT_CHAT_MESSAGES, chatMessages);
   }

   const QList<CS::IChatSystem::ChatRoom> rooms = this->chatSystem->getRooms();
   for (const CS::IChatSystem::ChatRoom& room : rooms)
      if (room.joined)
      {
         Protos::Common::ChatMessages chatMessages;
         this->chatSystem->getLastChatMessages(chatMessages,  std::numeric_limits<int>::max(), room.name);
         this->send(Common::MessageHeader::GUI_EVENT_CHAT_MESSAGES, chatMessages);
      }
}

void RemoteConnection::refreshAllInterfaces()
{
   this->interfaces = QNetworkInterface::allInterfaces();
}

/**
  * Without access, only an authentication message is accepted. A message is buffered and parsed before
  * 'onNewMessage(..)' can drop it: an unauthenticated client could otherwise make the Core allocate gigabytes.
  */
bool RemoteConnection::acceptsHeader(const Common::MessageHeader& header)
{
   return
      this->isAuthorized() ||
      (header.getType() == Common::MessageHeader::GUI_AUTHENTICATION && header.getPayloadSize() <= Common::Constants::MAX_GUI_HANDSHAKE_MESSAGE_SIZE);
}

/**
  * Without access, only an authentication message gets here, see 'acceptsHeader(..)'.
  */
void RemoteConnection::onNewMessage(const Common::Message& message)
{
   switch (message.getHeader().getType())
   {
   case Common::MessageHeader::GUI_STATE_RESULT:
      this->waitForStateResult = false;
      this->timerRefresh.start();
      break;

   case Common::MessageHeader::GUI_AUTHENTICATION:
      {
         // Authentication is a one-time handshake. Ignore retries after success,
         // including invalid ones, without resending state/history or closing the client.
         // Ignore them after a refusal too: its answer is delayed and the connection must stay mute until
         // it is sent, otherwise a client may pipeline as many password attempts as it wants during this delay.
         if (this->authenticationState != AuthenticationState::AwaitingResponse)
            break;

         const Protos::GUI::Authentication& authenticationMessage = message.getMessage<Protos::GUI::Authentication>();

         this->timerCloseSocket.stop();

         Protos::GUI::AuthenticationResult authResultMessage;

         // See 'Protos.GUI.AskForAuthentication'.
         if (!this->localTrusted)
         {
            if (authenticationMessage.protocol_version() < RCA::PROTOCOL_VERSION)
            {
               this->refuseAuthentication(Protos::GUI::AuthenticationResult::AUTH_PROTOCOL_OUTDATED);
               break;
            }

            const auto password = remotePassword();
            if (password.isNull())
            {
               this->refuseAuthentication(Protos::GUI::AuthenticationResult::AUTH_PASSWORD_NOT_DEFINED);
               break;
            }

            const QByteArray nonce = QByteArray::fromStdString(authenticationMessage.client_nonce());
            const QByteArray binding = this->channelBinding();
            if (nonce.size() != RCA::NONCE_SIZE || !RCA::equals(
                  QByteArray::fromStdString(authenticationMessage.client_proof()),
                  RCA::clientProof(password.key, this->saltChallenge, nonce, binding)))
            {
               this->refuseAuthentication(Protos::GUI::AuthenticationResult::AUTH_BAD_PASSWORD);
               break;
            }

            authResultMessage.set_core_proof(RCA::coreProof(password.key, this->saltChallenge, nonce, binding).toStdString());
         }

         authResultMessage.set_status(Protos::GUI::AuthenticationResult::AUTH_OK);
         this->authenticationState = AuthenticationState::Authenticated;
         this->send(Common::MessageHeader::GUI_AUTHENTICATION_RESULT, authResultMessage);
         this->refresh();
         this->sendLastChatMessages();
      }
      break;

   case Common::MessageHeader::GUI_LANGUAGE:
      {
         const Protos::GUI::Language& langMessage = message.getMessage<Protos::GUI::Language>();
         emit languageDefined(Common::ProtoHelper::getLang(langMessage.language()));
      }
      break;

   case Common::MessageHeader::GUI_CHANGE_PASSWORD:
      {
         // The client is authorized: a local one is trusted and a remote one has proven it knows the current password.
         const Protos::GUI::ChangePassword& passMessage = message.getMessage<Protos::GUI::ChangePassword>();

         if (passMessage.remove())
            SETTINGS.rm("remote_password");
         else
         {
            Common::SaltedPassword password;
            password.salt = passMessage.new_salt();
            password.kdfSalt = QByteArray::fromStdString(passMessage.new_kdf().salt());
            password.kdfMemory = passMessage.new_kdf().memory();
            password.kdfIterations = passMessage.new_kdf().iterations();
            password.key = QByteArray::fromStdString(passMessage.new_key());

            // The GUIs refuse the KDF parameters out of bounds.
            if (!password.isValid())
               break;

            SETTINGS.set("remote_password", password.toStr());
         }

         SETTINGS.save();
         this->refresh();
      }
      break;

   case Common::MessageHeader::GUI_SETTINGS:
      {
         const Protos::GUI::CoreSettings& coreSettingsMessage = message.getMessage<Protos::GUI::CoreSettings>();

         if (coreSettingsMessage.nick_optional_case() == Protos::GUI::CoreSettings::NickOptionalCase::kNick)
            this->peerManager->setNick(QString::fromStdString(coreSettingsMessage.nick()));

         try
         {
            QList<FM::IFileManager::SharedPath> sharedPaths;
            for (int i = 0; i < coreSettingsMessage.shared_paths_size(); i++)
               sharedPaths <<
                  FM::IFileManager::SharedPath{
                     QString::fromStdString(coreSettingsMessage.shared_paths(i).name()),
                     QString::fromStdString(coreSettingsMessage.shared_paths(i).path())
                  };
            this->fileManager->setSharedPaths(sharedPaths);
         }
         catch (FM::EntriesNotFoundException& e)
         {
            for (const QString& path : e.paths)
               L_WARN(QString("Path not found: %1").arg(path));
         }

         if (coreSettingsMessage.has_ignored_extensions())
         {
            const bool enabled = coreSettingsMessage.ignored_extensions().enabled();
            QStringList extensions;
            for (const std::string& extension : coreSettingsMessage.ignored_extensions().extensions())
            {
               // Same rule as 'Core::checkSettingsIntegrity()': an invalid term, like an empty one, could ignore all the files.
               const QString term = QString::fromStdString(extension);
               if (Common::Global::isIgnoredExtension(term) && !extensions.contains(term))
                  extensions << term;
            }

            SETTINGS.set("ignored_extensions_enabled", enabled);
            SETTINGS.set("ignored_extensions", extensions);

            // The file manager keeps its own copy: it doesn't read the settings while scanning.
            this->fileManager->setIgnoredExtensions(enabled, extensions);
         }

         QString currentAddressToListenTo = SETTINGS.get<QString>("listen_address");
         Protos::Common::Interface::Address::Protocol currentProtocol = static_cast<Protos::Common::Interface::Address::Protocol>(SETTINGS.get<quint32>("listen_any"));
         const QString& newAddressToListenTo = QString::fromStdString(coreSettingsMessage.listen_address());
         Protos::Common::Interface::Address::Protocol newProtocol = coreSettingsMessage.listen_any();
         SETTINGS.set("listen_address", newAddressToListenTo);
         SETTINGS.set("listen_any", static_cast<quint32>(newProtocol));
         if (currentAddressToListenTo != newAddressToListenTo || currentProtocol != newProtocol)
            this->networkListener->rebindSockets();

         SETTINGS.save();
         this->refresh();
      }
      break;

   case Common::MessageHeader::GUI_SEARCH:
      {
         const Protos::GUI::Search& searchMessage = message.getMessage<Protos::GUI::Search>();
         const Protos::Common::FindPattern& findPattern = searchMessage.pattern();

         // Special syntax to search in your own files.
         if (searchMessage.local())
         {
            QList<QString> extensions;
            extensions.reserve(findPattern.extension_filters_size());
            for (int i = 0; i < findPattern.extension_filters_size(); ++i)
               extensions << QString::fromStdString(findPattern.extension_filters(i));

            const QList<Protos::Common::FindResult>& results = this->fileManager->find(
               QString::fromStdString(findPattern.pattern()),
               extensions,
               findPattern.min_size() == 0 ? std::numeric_limits<qint64>::min() : (qint64)findPattern.min_size(),
               findPattern.max_size() == 0 ? std::numeric_limits<qint64>::max() : (qint64)findPattern.max_size(),
               findPattern.category(),
               SETTINGS.get<quint32>("max_number_of_result_shown"),
               std::numeric_limits<int>::max(),
               true
            );

            if (!results.isEmpty())
            {
               Protos::Common::FindResult result = results.first();
               result.mutable_peer_id()->set_hash(this->peerManager->getSelf()->getID().getData(), Common::Hash::HASH_SIZE);
               result.set_tag(searchMessage.tag());
               this->searchFound(result);
            }
         }
         else if (this->currentSearches.size() < MAX_NB_SEARCHES)
         {
            const auto search = this->networkListener->newSearch();
            if (search->search(findPattern) != 0)
            {
               this->currentSearches << search;
               const auto weakSearch = search.toWeakRef();
               const quint32 lifetime = SETTINGS.get<quint32>("search_lifetime");
               connect(search.data(), &NL::ISearch::found, this,
                  [this, weakSearch, lifetime, tag = searchMessage.tag()](const Protos::Common::FindResult& result) {
                     const auto search = weakSearch.toStrongRef();
                     // Timer delivery can be delayed by other events. Enforce the deadline here too.
                     if (search && search->elapsed() >= 0 && search->elapsed() < lifetime)
                     {
                        Protos::Common::FindResult guiResult(result);
                        guiResult.set_tag(tag);
                        this->searchFound(guiResult);
                     }
                  });
               const auto remaining = std::chrono::milliseconds(qMax<qint64>(0, qint64(lifetime) - search->elapsed()));
               QTimer::singleShot(remaining, Qt::PreciseTimer, this, [this, weakSearch] {
                  if (const auto search = weakSearch.toStrongRef())
                  {
                     // Disconnect even if another owner keeps the search alive.
                     search->disconnect(this);
                     this->currentSearches.removeOne(search);
                  }
               });
            }
         }
      }
      break;

   case Common::MessageHeader::GUI_BROWSE:
      {
         const Protos::GUI::Browse& browseMessage = message.getMessage<Protos::GUI::Browse>();

         const Common::Hash peerID(browseMessage.peer_id().hash());
         PM::IPeer* peer = this->peerManager->getPeer(peerID);

         // The result sent right now: our own entries, or nothing if the peer can't be asked.
         Protos::GUI::BrowseResult result;

         // The limit is checked before getEntries(): creating a request may already allocate a peer socket.
         if (peer && peer != this->peerManager->getSelf() && this->getEntriesResults.size() < MAX_NB_PEER_BROWSES)
         {
            Protos::Core::GetEntries getEntries;
            getEntries.mutable_dirs()->CopyFrom(browseMessage.dirs());
            getEntries.set_get_roots(browseMessage.get_roots());
            getEntries.set_nb_max_hashes_per_entry(Common::Constants::MAX_NB_HASHES_PER_ENTRY_GUI_BROWSE);

            const QSharedPointer<PM::IGetEntriesResult> entries = peer->getEntries(getEntries);
            if (!entries.isNull())
            {
               const PM::IGetEntriesResult* entriesPtr = entries.data();
               connect(entries.data(), &PM::IGetEntriesResult::result, this,
                  [this, entriesPtr, tag = browseMessage.tag()](const Protos::Core::GetEntriesResult& peerResult) {
                     this->getEntriesResult(entriesPtr, tag, peerResult);
                  });
               connect(entries.data(), &PM::IGetEntriesResult::timeout, this, [this, entriesPtr] { this->removeGetEntriesResult(entriesPtr); });
               this->getEntriesResults << entries;
               entries->start(); // Completion may be synchronous; ownership must already be registered.
               break;
            }
         }
         // If we want to browse our files.
         else if (peerID == this->peerManager->getSelf()->getID())
         {
            for (int i = 0; i < browseMessage.dirs().entries_size(); i++)
               result.add_entries()->CopyFrom(this->fileManager->getEntries(browseMessage.dirs().entries(i)));

            // Add the root directories if asked. Populate shared dirs with their base path.
            if (browseMessage.dirs().entries_size() == 0 || browseMessage.get_roots())
               result.add_entries()->CopyFrom(this->fileManager->getEntries());
         }

         result.set_tag(browseMessage.tag());
         this->send(Common::MessageHeader::GUI_BROWSE_RESULT, result);
      }
      break;

   case Common::MessageHeader::GUI_LOCAL_BROWSE:
      {
         // Bound queued work as well as the number of worker threads. There is no browse-error
         // response in this protocol, so an overloaded connection is closed rather than returning
         // a misleading empty or partial directory listing.
         if (this->nbLocalBrowses >= MAX_NB_LOCAL_BROWSES)
         {
            this->close();
            break;
         }
         // A child of the connection: a watcher deleted with it cancels and dequeues its job, see below.
         auto* watcher = new QFutureWatcher<Protos::GUI::LocalBrowseResult>(this);
         ++this->nbLocalBrowses;
         connect(watcher, &QFutureWatcher<Protos::GUI::LocalBrowseResult>::finished, this, [this, watcher] {
            --this->nbLocalBrowses;
            watcher->deleteLater();
            if (!this->isListening())
               return;
            try
            {
               this->send(Common::MessageHeader::GUI_LOCAL_BROWSE_RESULT, watcher->result());
            }
            catch (...)
            {
               L_WARN("Unable to complete local browsing");
               this->close();
            }
         });
         const auto job = localBrowse(message.getMessage<Protos::GUI::LocalBrowse>());
         connect(watcher, &QObject::destroyed, job.cancel);
         watcher->setFuture(job.future);
      }
      break;

   case Common::MessageHeader::GUI_LOCAL_BROWSE_QUICK_ACCESS:
      {
         const Protos::GUI::LocalBrowseQuickAccess& browseMessage =
            message.getMessage<Protos::GUI::LocalBrowseQuickAccess>();

         Protos::GUI::LocalBrowseQuickAccessResult result;
         result.set_tag(browseMessage.tag());

         for (const auto& folder : Common::Global::getQuickAccessFolders())
         {
            auto quickAccessResult = result.mutable_quick_access()->Add();

            quickAccessResult->set_name(folder.name.toStdString());
            quickAccessResult->set_path(folder.path.toStdString());
         }

         this->send(Common::MessageHeader::GUI_LOCAL_BROWSE_QUICK_ACCESS_RESULT, result);
      }
      break;

   case Common::MessageHeader::GUI_CANCEL_DOWNLOADS:
      {
         const Protos::GUI::CancelDownloads& cancelDownloadsMessage = message.getMessage<Protos::GUI::CancelDownloads>();

         if (cancelDownloadsMessage.complete())
            this->downloadManager->removeAllCompleteDownloads();

         this->downloadManager->removeDownloads(toList(cancelDownloadsMessage.ids()));

         this->refresh();
      }
      break;

   case Common::MessageHeader::GUI_PAUSE_DOWNLOADS:
      {
         const Protos::GUI::PauseDownloads& pauseDownloadsMessage = message.getMessage<Protos::GUI::PauseDownloads>();

         this->downloadManager->pauseDownloads(toList(pauseDownloadsMessage.ids()), pauseDownloadsMessage.pause());

         this->refresh();
      }
      break;

   case Common::MessageHeader::GUI_MOVE_DOWNLOADS:
      {
         const Protos::GUI::MoveDownloads& moveDownloadsMessage = message.getMessage<Protos::GUI::MoveDownloads>();

         this->downloadManager->moveDownloads(
            toList(moveDownloadsMessage.ids_ref()),
            toList(moveDownloadsMessage.ids_to_move()),
            moveDownloadsMessage.position()
         );

         this->refresh();
      }
      break;

   case Common::MessageHeader::GUI_DOWNLOAD:
      {
         const Protos::GUI::Download& downloadMessage = message.getMessage<Protos::GUI::Download>();

         PM::IPeer* peer = this->peerManager->getPeer(downloadMessage.peer_id().hash());

         if (peer)
         {
            if (downloadMessage.has_destination_directory_id())
               this->downloadManager->addDownload(
                  downloadMessage.entry(),
                  peer,
                  downloadMessage.destination_directory_id().hash(),
                  QString::fromStdString(downloadMessage.destination_path())
               );
            else
               this->downloadManager->addDownload(
                  downloadMessage.entry(),
                  peer,
                  QString::fromStdString(downloadMessage.destination_path())
               );
         }

         this->refresh();
      }
      break;

   case Common::MessageHeader::GUI_CHAT_MESSAGE:
      {
         const Protos::GUI::ChatMessage& chatMessage = message.getMessage<Protos::GUI::ChatMessage>();

         QList<Common::Hash> peerIDsAnswer;
         peerIDsAnswer.reserve(chatMessage.peer_ids_answer_size());
         for (const auto& peerID : chatMessage.peer_ids_answer())
            peerIDsAnswer.append(Common::Hash(peerID.hash()));

         CS::IChatSystem::SendStatus status = this->chatSystem->send(
            QString::fromStdString(chatMessage.message()),
            QString::fromStdString(chatMessage.room()),
            peerIDsAnswer
         );

         Protos::GUI::ChatMessageResult result;
         result.set_status(status == CS::IChatSystem::SendStatus::OK ? Protos::GUI::ChatMessageResult::OK : (status == CS::IChatSystem::SendStatus::MESSAGE_TOO_LARGE ? Protos::GUI::ChatMessageResult::MESSAGE_TOO_LARGE : Protos::GUI::ChatMessageResult::ERROR_UNKNOWN));
         this->send(Common::MessageHeader::GUI_CHAT_MESSAGE_RESULT, result);
      }
      break;

   case Common::MessageHeader::GUI_JOIN_ROOM:
      {
         const Protos::GUI::JoinRoom& joinRoomMessage = message.getMessage<Protos::GUI::JoinRoom>();

         this->chatSystem->joinRoom(QString::fromStdString(joinRoomMessage.name()));
      }
      break;

   case Common::MessageHeader::GUI_LEAVE_ROOM:
      {
         const Protos::GUI::LeaveRoom& leaveRoomMessage = message.getMessage<Protos::GUI::LeaveRoom>();

         this->chatSystem->leaveRoom(QString::fromStdString(leaveRoomMessage.name()));
      }
      break;

   case Common::MessageHeader::GUI_REFRESH:
      this->refresh();
      break;

   case Common::MessageHeader::GUI_REFRESH_NETWORK_INTERFACES:
      this->refreshAllInterfaces();
      this->refresh();
      break;

   default:;
   }
}

void RemoteConnection::onDisconnected()
{
   // Socket signals may call this synchronously while a message is being dispatched.
   this->stopListening();
   this->deleteLater();
}
