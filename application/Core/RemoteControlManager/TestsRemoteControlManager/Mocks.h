#pragma once

#include <algorithm>
#include <cstring>
#include <utility>
#include <QElapsedTimer>

#include <priv/RemoteConnection.h>
#include <Core/PeerManager/priv/Log.h>
#include <Core/PeerManager/priv/PeerManager.h>
#include <Core/PeerManager/priv/Peer.h>

// An in-memory socket makes data buffered before startListening deterministic.
class BufferedSocket : public QTcpSocket
{
public:
   QByteArray input;
   QByteArray output;

   explicit BufferedSocket(bool local = true)
   {
      this->setOpenMode(QIODevice::ReadWrite | QIODevice::Unbuffered);
      this->setSocketState(QAbstractSocket::ConnectedState);
      this->setPeerAddress(QHostAddress(local ? "127.0.0.1" : "192.0.2.1"));
   }

   qint64 bytesAvailable() const override { return QTcpSocket::bytesAvailable() + this->input.size(); }
   bool atEnd() const override { return this->bytesAvailable() == 0; }
   void close() override
   {
      if (this->state() == QAbstractSocket::UnconnectedState)
         return;
      this->setSocketState(QAbstractSocket::UnconnectedState);
      this->setOpenMode(QIODevice::NotOpen);
      emit disconnected();
   }

   void receive(Common::MessageHeader::MessageType type, const google::protobuf::Message& message)
   {
      QByteArray bytes(Common::MessageHeader::HEADER_SIZE + message.ByteSizeLong(), Qt::Uninitialized);
      Common::Message::writeMessageToBuffer(bytes.data(), bytes.size(),
         Common::MessageHeader(type, message.ByteSizeLong(), Common::Hash()), &message);
      this->input += bytes;
      emit readyRead();
   }

   // Only a header, its body never arrives.
   void receiveHeader(Common::MessageHeader::MessageType type, quint32 size)
   {
      QByteArray bytes(Common::MessageHeader::HEADER_SIZE, Qt::Uninitialized);
      Common::MessageHeader::writeHeader(bytes.data(), Common::MessageHeader(type, size, Common::Hash()));
      this->input += bytes;
      emit readyRead();
   }

   QList<Common::Message> messages() const
   {
      QList<Common::Message> result;
      qsizetype offset = 0;
      while (offset < this->output.size())
      {
         auto message = Common::Message::readMessage(this->output.constData() + offset, this->output.size() - offset);
         offset += Common::MessageHeader::HEADER_SIZE + message.getHeader().getPayloadSize();
         result << message;
      }
      return result;
   }

protected:
   qint64 readData(char* data, qint64 size) override
   {
      const qint64 count = qMin(size, qint64(this->input.size()));
      std::memcpy(data, this->input.constData(), count);
      this->input.remove(0, count);
      return count;
   }
   qint64 writeData(const char* data, qint64 size) override
   {
      this->output.append(data, size);
      return size;
   }
};

class FileManager : public FM::IFileManager
{
public:
   QList<Protos::Common::FindResult> searchResults;
   void setSharedPaths(const QList<SharedPath>&) override {}
   QPair<Common::SharedEntry, QString> addASharedPath(const QString&) override { return {}; }
   QList<Common::SharedEntry> getSharedEntries() const override { return {}; }
   QList<std::pair<bool, QStringList>> ignoredExtensions; // Each call of 'setIgnoredExtensions(..)'.
   void setIgnoredExtensions(bool enabled, const QStringList& extensions) override { this->ignoredExtensions << std::make_pair(enabled, extensions); }
   QString getSharedEntry(const Common::Hash&) const override { return {}; }
   QSharedPointer<FM::IChunk> getChunk(const Common::Hash&) const override { return {}; }
   QList<QSharedPointer<FM::IChunk>> getAllChunks(const Protos::Common::Entry&, const QList<Common::Hash>&) const override { return {}; }
   void updateFromQueueEntry(const Protos::Queue::Queue_Entry&) override {}
   QList<QSharedPointer<FM::IChunk>> newFile(Protos::Common::Entry&) override { return {}; }
   void newDirectory(Protos::Common::Entry&) override {}
   QSharedPointer<FM::IGetHashesResult> getHashes(const Protos::Common::Entry&) override { return {}; }
   void prioritizeEntriesToHash(const QList<Protos::Common::Entry>&) override {}
   QSharedPointer<FM::IGetEntriesResult> getScannedEntries(const Protos::Common::Entry&, int) override { return {}; }
   Protos::Common::Entries getEntries(const Protos::Common::Entry&, int) override { return {}; }
   Protos::Common::Entries getEntries() override { return {}; }
   QList<Protos::Common::FindResult> find(const QString&, int, int) override { return {}; }
   QList<Protos::Common::FindResult> find(const QString&, const QList<QString>&, qint64, qint64, Protos::Common::FindPattern_Category, int, int, bool) override { return this->searchResults; }
   QBitArray haveChunks(const QList<Common::Hash>&) override { return {}; }
   qint64 getAmount() override { return 0; }
   CacheStatus getCacheStatus() const override { return UP_TO_DATE; }
   int getProgress() const override { return 0; }
   QString getWordIndex_debug() const override { return {}; }
   QString getSimilarFiles_debug() const override { return {}; }
   QString getCacheTree_debug() const override { return {}; }
};

// A history of transfer rates, given as 'Common::TransferRateCalculator::getTransferRatesRange(..)' does.
struct TransferRatesHistory
{
   QList<quint64> rates { 0 }; // The known samples, the last one is 'lastSample'.
   quint64 lastSample = 0;

   std::pair<QList<quint64>, quint64> from(quint64 from) const
   {
      const quint64 first = this->lastSample + 1 - this->rates.size();
      from = std::max(from, first);
      if (from > this->lastSample)
         return { {}, from - 1 };
      return { this->rates.mid(from - first), this->lastSample };
   }
};

class UploadManager : public UM::IUploadManager
{
public:
   TransferRatesHistory rates;
   QList<UM::IChunksUploader*> getChunksUploaders() const override { return {}; }
   quint64 getUploadRate() override { return this->rates.rates.last(); }
   std::pair<QList<quint64>, quint64> getUploadRatesFrom(quint64 from) override { return this->rates.from(from); }
};

class DownloadManager : public DM::IDownloadManager
{
public:
   QList<DM::IDownload*> downloads;
   TransferRatesHistory rates;
   void addDownload(const Protos::Common::Entry&, PM::IPeer*, const Common::Hash&, const QString&) override {}
   void addDownload(const Protos::Common::Entry&, PM::IPeer*, const QString&) override {}
   QList<DM::IDownload*> getDownloads() const override { return this->downloads; }
   void moveDownloads(const QList<quint64>&, const QList<quint64>&, Protos::GUI::MoveDownloads::Position) override {}
   void removeAllCompleteDownloads() override {}
   void removeDownloads(QList<quint64>) override {}
   void pauseDownloads(QList<quint64>, bool) override {}
   QList<QSharedPointer<DM::IChunkDownloader>> getTheFirstUnfinishedChunks(int) override { return {}; }
   QList<QSharedPointer<DM::IChunkDownloader>> getTheOldestUnfinishedChunks(int) override { return {}; }
   quint64 getDownloadRate() override { return this->rates.rates.last(); }
   std::pair<QList<quint64>, quint64> getDownloadRatesFrom(quint64 from) override { return this->rates.from(from); }
};

class ChatSystem : public CS::IChatSystem
{
public:
   SendStatus send(const QString&, const QString&, const QList<Common::Hash>&) override { return SendStatus::OK; }
   void getLastChatMessages(Protos::Common::ChatMessages&, int, const QString&) const override {}
   QList<ChatRoom> getRooms() const override { return {}; }
   void joinRoom(const QString&) override {}
   void leaveRoom(const QString&) override {}
};

class Search : public NL::ISearch
{
public:
   quint64 tag = 1;
   qint64 forcedElapsed = -1;
   QElapsedTimer timer;

   quint64 search(const Protos::Common::FindPattern&) override
   {
      if (this->tag != 0)
         this->timer.start();
      return this->tag;
   }
   qint64 elapsed() override { return this->forcedElapsed >= 0 ? this->forcedElapsed : this->timer.elapsed(); }
   void deliver()
   {
      Protos::Common::FindResult result;
      result.set_tag(this->tag);
      emit found(result);
   }
};

class NetworkListener : public NL::INetworkListener
{
public:
   bool failSearch = false;
   QList<QWeakPointer<Search>> searches;

   QSharedPointer<NL::ISearch> newSearch() override
   {
      auto search = QSharedPointer<Search>::create();
      search->tag = this->failSearch ? 0 : this->searches.size() + 1;
      this->searches << search.toWeakRef();
      return search;
   }
   void rebindSockets() override {}
   int getMaxUDPMessageSize() const override { return 65507; }
   SendStatus send(Common::MessageHeader::MessageType, const google::protobuf::Message&, const Common::Hash&) override { return SendStatus::OK; }
};

class BrowseEntries : public PM::IGetEntriesResult
{
public:
   int mode;
   bool started = false;
   explicit BrowseEntries(int mode) : IGetEntriesResult(1000), mode(mode) {}
   void start() override
   {
      this->started = true;
      if (this->mode == 1)
         this->complete();
      else if (this->mode == 2)
         emit timeout();
   }
   void complete()
   {
      Protos::Core::GetEntriesResult response;
      response.add_results()->mutable_entries()->add_entries()->set_name("test entry");
      emit result(response);
   }
   void doDeleteLater() override { this->deleteLater(); }
};

class BrowsePeer : public PM::Peer
{
public:
   int mode = 0; // Pending, immediate result, immediate timeout, or unavailable.
   int requests = 0;
   QList<QWeakPointer<BrowseEntries>> entries;
   BrowsePeer() : Peer(nullptr, {}, Common::Hash::rand()) {}
   QSharedPointer<PM::IGetEntriesResult> getEntries(const Protos::Core::GetEntries&) override
   {
      ++this->requests;
      if (this->mode == 3)
         return {};
      auto result = QSharedPointer<BrowseEntries>(new BrowseEntries(this->mode), &BrowseEntries::doDeleteLater);
      this->entries << result.toWeakRef();
      return result;
   }
};

class BrowsePeerManager : public PM::PeerManager
{
public:
   BrowsePeer peer;
   BrowsePeerManager() : PeerManager({}) {}
   PM::IPeer* getPeer(const Common::Hash& id) override
   {
      return id == this->peer.getID() ? &this->peer : PeerManager::getPeer(id);
   }
};
