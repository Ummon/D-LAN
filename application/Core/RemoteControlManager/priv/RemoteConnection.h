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
  
#pragma once

#include <QObject>
#include <QSharedPointer>
#include <QTcpSocket>
#include <QTimer>
#include <QList>
#include <QLocale>
#include <QNetworkInterface>

#include <google/protobuf/message.h>

#include <Protos/gui_protocol.pb.h>
#include <Protos/common.pb.h>

#include <Common/Uncopyable.h>
#include <Common/SaltedPassword.h>
#include <Common/Network/MessageHeader.h>
#include <Common/Network/MessageSocket.h>
#include <Common/LogManager/Builder.h>
#include <Common/LogManager/IEntry.h>
#include <Common/LogManager/ILogger.h>
#include <Common/LogManager/ILoggerHook.h>
#include <Core/FileManager/IFileManager.h>
#include <Core/PeerManager/IPeerManager.h>
#include <Core/PeerManager/IGetEntriesResult.h>
#include <Core/UploadManager/IUploadManager.h>
#include <Core/DownloadManager/IDownloadManager.h>
#include <Core/NetworkListener/INetworkListener.h>
#include <Core/NetworkListener/ISearch.h>
#include <Core/ChatSystem/IChatSystem.h>

namespace RCM
{
   class RemoteConnection : public Common::MessageSocket
   {
      Q_OBJECT

      static const int MAX_DELAY_WAITING_AUTH_RES = 5000; // [ms]. We close the socket if we don't receive a response after this delay when sending the message 'Protos.GUI.AskForAuthentication'.
      static constexpr int MAX_NB_SEARCHES = 100; // Maximum outstanding network searches per GUI connection.
      static constexpr int MAX_NB_PEER_BROWSES = 32; // Pending peer requests per GUI connection.
      static constexpr int MAX_NB_LOCAL_BROWSES = 8; // Pending local browses per GUI connection.

   protected:
      class Logger : public ILogger
      {
      public:
         void logDebug(const QString& message);
         void logError(const QString& message);
      };

   public:
      RemoteConnection(
         QSharedPointer<FM::IFileManager> fileManager,
         QSharedPointer<PM::IPeerManager> peerManager,
         QSharedPointer<UM::IUploadManager> uploadManager,
         QSharedPointer<DM::IDownloadManager> downloadManager,
         QSharedPointer<NL::INetworkListener> networkListener,
         QSharedPointer<CS::IChatSystem> chatSystem,
         QTcpSocket* socket,
         bool localTrusted // Local clients don't have to provide the password.
      );
      ~RemoteConnection();

      // The password asked to the remote clients as saved in the settings, null if it isn't defined.
      static Common::SaltedPassword remotePassword();

      // Call once the owner has registered the connection and connected its signals.
      void startListening() override;

      void send(Common::MessageHeader::MessageType type, const google::protobuf::Message& message) override;
      void send(Common::MessageHeader::MessageType type) override;

      bool isLocal() const override;

   signals:
      void deleted(RCM::RemoteConnection*);
      void languageDefined(QLocale);

   private slots:
      void refresh();

      void newChatMessages(const Protos::Common::ChatMessages& messages);
      void searchFound(const Protos::Common::FindResult& result);

      void newLogEntry(QSharedPointer<LM::IEntry> entry);
      void sendLogMessages();

   private:
      bool isAuthorized() const;
      bool canBeSent(Common::MessageHeader::MessageType type) const;

      void askForAuthentication();
      QByteArray channelBinding() const;
      void refuseAuthentication(Protos::GUI::AuthenticationResult::Status status);

      void getEntriesResult(const PM::IGetEntriesResult* getEntriesResult, quint64 tag, const Protos::Core::GetEntriesResult& entries);
      void removeGetEntriesResult(const PM::IGetEntriesResult* getEntriesResult);
      void sendLastChatMessages();

      void refreshAllInterfaces();

      bool acceptsHeader(const Common::MessageHeader& header) override;
      void onNewMessage(const Common::Message& message) override;
      void onStartListening() override;
      void onDisconnected() override;

      QSharedPointer<FM::IFileManager> fileManager;
      QSharedPointer<PM::IPeerManager> peerManager;
      QSharedPointer<UM::IUploadManager> uploadManager;
      QSharedPointer<DM::IDownloadManager> downloadManager;
      QSharedPointer<NL::INetworkListener> networkListener;
      QSharedPointer<CS::IChatSystem> chatSystem;

      QSharedPointer<LM::ILoggerHook> loggerHook;

      Protos::GUI::EventLogMessages eventLogMessages; // The next log messages to send are buffered in this member.
      QTimer sendLogMessagesTimer;

      bool waitForStateResult; // To avoid to send refresh messages when we are already waiting an acknowledgment for a refresh message.

      QTimer timerRefresh;
      QTimer timerCloseSocket;

      QList<QSharedPointer<NL::ISearch>> currentSearches;
      QList<QSharedPointer<PM::IGetEntriesResult>> getEntriesResults;
      int nbLocalBrowses = 0;

      bool started = false;
      const bool localTrusted;
      enum class AuthenticationState { AwaitingResponse, Authenticated, Refused };
      AuthenticationState authenticationState = AuthenticationState::AwaitingResponse;
      quint64 saltChallenge;

      QList<QNetworkInterface> interfaces; // We are caching the interfaces because the call of 'QNetworkInterface::allInterfaces()' for each refresh is too heavy.

      quint64 lastTransferRateSampleSent = 0;
   };
}
