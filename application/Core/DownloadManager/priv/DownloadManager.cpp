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

#include <priv/DownloadManager.h>
using namespace DM;

#include <QStringBuilder>
#include <QDir>
#include <QPointer>

#include <Protos/queue.pb.h>

#include <Common/Settings.h>
#include <Common/Constants.h>
#include <Common/ProtoHelper.h>

#include <Core/FileManager/Exceptions.h>

#include <priv/FileDownload.h>
#include <priv/DirDownload.h>
#include <priv/DownloadPredicate.h>
#include <priv/Constants.h>
#include <Utils.h>

LOG_INIT_CPP(DownloadManager)

DownloadManager::DownloadManager(QSharedPointer<FM::IFileManager> fileManager, QSharedPointer<PM::IPeerManager> peerManager) :
   NUMBER_OF_DOWNLOADER(static_cast<int>(SETTINGS.get<quint32>("number_of_downloader"))),
   fileManager(fileManager),
   peerManager(peerManager),
   threadPool(NUMBER_OF_DOWNLOADER),
   scanPending(false),
   queueChanged(false),
   queueLoaded(false)
{
   this->threadPool.setStackSize(MIN_DOWNLOAD_THREAD_STACK_SIZE + SETTINGS.get<quint32>("buffer_size_writing"));

   // A request isn't sent from within the notification of a free peer but once the control returns to the event loop.
   // The download which frees its peer may be stopped along with others, paused or removed together for example:
   // none of them is then asked something only to be stopped right after, and the queue isn't used while it's being changed.
   connect(&this->occupiedPeersAskingForHashes, &OccupiedPeers::newFreePeer, this, &DownloadManager::peerNoLongerAskingForHashes, Qt::QueuedConnection);
   connect(&this->occupiedPeersAskingForEntries, &OccupiedPeers::newFreePeer, this, &DownloadManager::peerNoLongerAskingForEntries, Qt::QueuedConnection);
   // Neither is a transfer started from within the notification, see 'scheduleScan()'.
   connect(&this->occupiedPeersDownloadingChunk, &OccupiedPeers::newFreePeer, this, &DownloadManager::peerNoLongerDownloadingChunk);

   // We wait the shared entries are scanned before loading the downloads queue.
   connect(
      this->fileManager.data(),
      &FM::IFileManager::fileCacheScanningComplete,
      this,
      &DownloadManager::fileCacheScanningComplete
   );

   this->startErroneousDownloadTimer.setInterval(RESTART_DOWNLOADS_PERIOD_IF_ERROR);
   this->startErroneousDownloadTimer.setSingleShot(true);
   connect(&this->startErroneousDownloadTimer, &QTimer::timeout, this, &DownloadManager::restartErroneousDownloads);

   this->saveTimer.setInterval(SETTINGS.get<quint32>("save_queue_period"));
   connect(&this->saveTimer, &QTimer::timeout, this, &DownloadManager::saveQueueToFile);

   connect(this->peerManager.data(), &PM::IPeerManager::peerBecomesAvailable, this, &DownloadManager::peerBecomesAvailable);
}

DownloadManager::~DownloadManager()
{
   this->queueChanged = true;
   this->saveQueueToFile();

   L_DEBU("DownloadManager deleted");
}

void DownloadManager::addDownload(
   const Protos::Common::Entry& remoteEntry,
   PM::IPeer* peerSource,
   const Common::Hash& destinationDirectoryID,
   const QString& relativePath)
{
   this->addDownload(
      remoteEntry,
      peerSource,
      destinationDirectoryID,
      relativePath,
      Protos::Queue::Queue::Entry::QUEUED
   );
}

void DownloadManager::addDownload(
   const Protos::Common::Entry& remoteEntry,
   PM::IPeer* peerSource,
   const QString& absolutePath
)
{
   if (absolutePath.isEmpty())
   {
      this->addDownload(
         remoteEntry,
         peerSource,
         Common::Hash(),
         "",
         Protos::Queue::Queue::Entry::QUEUED
      );
   }
   else
   {
      if (remoteEntry.type() == Protos::Common::Entry::FILE)
      {
         Protos::Common::Entry localEntry(remoteEntry);
         localEntry.set_name(Utils::localName(remoteEntry).toStdString());
         localEntry.clear_shared_entry();
         localEntry.clear_path();
         localEntry.set_exists(false);
         // A pending file destination is kept in the queue without sharing its parent.
         localEntry.mutable_shared_entry()->set_path(
            QDir(absolutePath).absoluteFilePath(QString::fromStdString(localEntry.name())).toStdString());
         if (this->addDownloadIntoASharedDirectory(remoteEntry, peerSource, Common::Path(QString::fromStdString(localEntry.shared_entry().path()))))
            return;
         this->addDownload(remoteEntry, localEntry, peerSource, Protos::Queue::Queue::Entry::QUEUED);
         return;
      }
      const QString name = Utils::localName(remoteEntry);
      const QString destination = QDir(absolutePath).absoluteFilePath(name) + '/';
      if (this->addDownloadIntoASharedDirectory(remoteEntry, peerSource, Common::Path(destination)))
         return;
      if (!QDir(absolutePath).exists() || !QDir().mkpath(destination))
      {
         L_WARN(QString("Unable to create the following directory: %1").arg(destination));
         return;
      }
      try
      {
         const auto result = this->fileManager->addASharedPath(destination);
         Protos::Common::Entry localEntry(remoteEntry);
         localEntry.clear_shared_entry();
         localEntry.set_exists(false);
         localEntry.mutable_shared_entry()->mutable_id()->set_hash(result.first.ID.getData(), Common::Hash::HASH_SIZE);
         localEntry.mutable_shared_entry()->set_path(result.first.path.toString().toStdString());
         localEntry.mutable_shared_entry()->set_shared_name(result.first.getName().toStdString());
         if (result.second == "/")
         {
            // The downloaded directory is itself the shared root.
            localEntry.clear_path();
            localEntry.clear_name();
         }
         else
         {
            localEntry.set_path(result.second.chopped(name.size() + 1).toStdString());
            localEntry.set_name(name.toStdString());
         }
         this->addDownload(remoteEntry, localEntry, peerSource, Protos::Queue::Queue::Entry::QUEUED);
      }
      catch (FM::EntriesNotFoundException& e)
      {
         L_WARN(QString("The following item isn't found: %1").arg(destination));
      }
      catch (FM::UnableToCreateSharedEntry& e)
      {
         L_WARN(QString("Unable to share the following directory: %1").arg(destination));
      }
   }
}

/**
  * Insert a new download at the given position, -1 to append it.
  */
Download* DownloadManager::addDownload(
   const Protos::Common::Entry& remoteEntry,
   PM::IPeer* peerSource,
   const Common::Hash& destinationDirectoryID,
   const QString& localRelativePath,
   Protos::Queue::Queue::Entry::Status status,
   int position
)
{
   Protos::Common::Entry localEntry(remoteEntry);
   localEntry.set_name(Utils::localName(remoteEntry).toStdString());

   localEntry.clear_shared_entry();
   localEntry.set_exists(false);

   localEntry.set_path(localRelativePath.toStdString());
   if (!destinationDirectoryID.isNull())
      localEntry.mutable_shared_entry()->mutable_id()->set_hash(destinationDirectoryID.getData(), Common::Hash::HASH_SIZE);

   return this->addDownload(remoteEntry, localEntry, peerSource, status, position);
}

/**
  * Insert a new download at the given position, -1 to append it.
  */
Download* DownloadManager::addDownload(
   const Protos::Common::Entry& remoteEntry,
   const Protos::Common::Entry& localEntry,
   PM::IPeer* peerSource,
   Protos::Queue::Queue::Entry::Status status,
   int position
)
{
   Download* newDownload = nullptr;

   // We do not create a new download if a similar one is already in queue. This test can be CPU expensive.
   if (this->downloadQueue.isEntryAlreadyQueued(localEntry))
   {
      QString sharedDir = this->fileManager->getSharedEntry(localEntry.shared_entry().id().hash());

      L_USER(tr("The file '%1' is already in queue").arg(sharedDir + Common::ProtoHelper::getPath(localEntry).toString()));
      return newDownload;
   }

   switch (remoteEntry.type())
   {
   case Protos::Common::Entry_Type_DIR:
      {
         DirDownload* dirDownload = new DirDownload(
            this->fileManager,
            this->occupiedPeersAskingForEntries,
            peerSource,
            remoteEntry,
            localEntry
         );
         newDownload = dirDownload;
         connect(dirDownload, &DirDownload::newEntries, this, &DownloadManager::newEntries, Qt::DirectConnection);
      }
      break;

   case Protos::Common::Entry_Type_FILE:
      {
         FileDownload* fileDownload = new FileDownload(
            this->fileManager,
            this->linkedPeers,
            this->occupiedPeersAskingForHashes,
            this->occupiedPeersDownloadingChunk,
            this->threadPool,
            peerSource,
            remoteEntry,
            localEntry,
            this->transferRateCalculator,
            status,
            &this->downloadQueue
         );
         newDownload = fileDownload;
         connect(fileDownload, &FileDownload::newHashKnown, this, &DownloadManager::setQueueChanged, Qt::DirectConnection);
      }
      break;

   default:
      return nullptr;
   }

   connect(newDownload, &Download::becomeErroneous, this, &DownloadManager::downloadStatusBecomeErroneous);
   // A download may leave its erroneous state by itself (for example when its peers change), the queue must be rescanned
   // otherwise it may wait until the next free peer.
   connect(newDownload, &Download::noLongerErroneous, this, &DownloadManager::scheduleScan);
   this->downloadQueue.insert(position == -1 ? this->downloadQueue.size() : position, newDownload);
   newDownload->start();

   this->setQueueChanged();

   return newDownload;
}

/**
  * If 'destination' (a file or a directory) is inside a shared directory, the download is added there.
  * @return 'true' if the download has been added.
  */
bool DownloadManager::addDownloadIntoASharedDirectory(const Protos::Common::Entry& remoteEntry, PM::IPeer* peerSource, const Common::Path& destination)
{
   for (const auto& shared : this->fileManager->getSharedEntries())
      if (!shared.path.isFile() && destination.isSubOf(shared.path))
      {
         const auto relative = destination.removeLastElement().toString().mid(shared.path.toString().size());
         this->addDownload(remoteEntry, peerSource, shared.ID, '/' + relative);
         return true;
      }
   return false;
}

QList<IDownload*> DownloadManager::getDownloads() const
{
   QList<IDownload*> listDownloads;

   // A bit heavy . . .
   listDownloads.reserve(this->downloadQueue.size());
   for (int i = 0; i < this->downloadQueue.size(); i++)
   {
      Download* download = this->downloadQueue[i];
      if (download->getStatus() != Protos::Common::DownloadStatus::DELETED)
         listDownloads << download;
   }

   return listDownloads;
}

void DownloadManager::moveDownloads(
   const QList<quint64>& downloadIDRefs,
   const QList<quint64>& downloadIDs,
   Protos::GUI::MoveDownloads::Position position
)
{
   this->downloadQueue.moveDownloads(downloadIDRefs, downloadIDs, position);

   this->setQueueChanged();
}

/**
  * The completed downloads are all removed in one pass, see 'DownloadQueue::removeDownloads(..)'.
  */
void DownloadManager::removeAllCompleteDownloads()
{
   IsComplete isComplete;
   if (this->downloadQueue.removeDownloads(isComplete))
      this->setQueueChanged();
}

void DownloadManager::removeDownloads(QList<quint64> IDs)
{
   if (IDs.isEmpty())
      return;

   IsContainedInAList isContainedInAList(IDs);
   if (this->downloadQueue.removeDownloads(isContainedInAList))
      this->setQueueChanged();
}

void DownloadManager::pauseDownloads(QList<quint64> IDs, bool pause)
{
   if (IDs.isEmpty())
      return;

   if (this->downloadQueue.pauseDownloads(IDs, pause))
      this->setQueueChanged();

   if (!pause)
      this->scheduleScan();
}

QList<QSharedPointer<IChunkDownloader>> DownloadManager::getTheFirstUnfinishedChunks(int n)
{
   QList<QSharedPointer<IChunkDownloader>> unfinishedChunks;

   DownloadQueue::ScanningIterator<IsDownloadable> i(this->downloadQueue);
   FileDownload* fileDownload;
   while (unfinishedChunks.size() < n && (fileDownload = static_cast<FileDownload*>(i.next())))
   {
      // 'false' because we always want the first (unfinished) chunks.
      fileDownload->getUnfinishedChunks(unfinishedChunks, n - unfinishedChunks.size(), false);
   }

   return unfinishedChunks;
}

QList<QSharedPointer<IChunkDownloader>> DownloadManager::getTheOldestUnfinishedChunks(int n)
{
   return this->downloadQueue.getTheOldestUnfinishedChunks(n);
}

quint64 DownloadManager::getDownloadRate()
{
   return this->transferRateCalculator.getTransferRate();
}

std::pair<QList<quint64>, quint64> DownloadManager::getDownloadRatesFrom(quint64 from)
{
   return this->transferRateCalculator.getTransferRatesRange(from);
}

void DownloadManager::peerBecomesAvailable(PM::IPeer* peer)
{
   this->downloadQueue.peerBecomesAvailable(peer);

   // To handle the case where the peers source of some downloads without all
   // the hashes become alive after being dead for a while. The hashes must be re-asked.
   this->occupiedPeersAskingForEntries.newPeer(peer);
   this->occupiedPeersAskingForHashes.newPeer(peer);
   this->occupiedPeersDownloadingChunk.newPeer(peer);
}

void DownloadManager::fileCacheScanningComplete()
{
   this->loadQueueFromFile();
}

/**
  * Called when a directory knows its children. The children replace the directory.
  * The directory is removed from the queue and deleted.
  */
void DownloadManager::newEntries(const Protos::Common::Entries& remoteEntries)
{
   DirDownload* dirDownload = static_cast<DirDownload*>(this->sender());
   int position = this->downloadQueue.find(dirDownload);
   if (position == -1)
      return;
   this->downloadQueue.remove(position);
   // Expansion may add nothing (an empty listing or children already queued).
   this->setQueueChanged();

   const Protos::Common::Entry& localEntry = dirDownload->getLocalEntry();
   const QString relativePath = QString::fromStdString(localEntry.path()).append(localEntry.name()).append("/");

   // Add files first then directories.
   for (auto type : QList<Protos::Common::Entry::Type> { Protos::Common::Entry::FILE, Protos::Common::Entry::DIR })
   {
      for (int n = 0; n < remoteEntries.entries_size(); n++)
         if (remoteEntries.entries(n).type() == type)
         {
            if (
               this->addDownload(
                  remoteEntries.entries(n),
                  dirDownload->getPeerSource(),
                  localEntry.has_shared_entry() ? localEntry.shared_entry().id().hash() : Common::Hash(),
                  relativePath,
                  Protos::Queue::Queue::Entry::QUEUED,
                  position
               )
            )
               position += 1;
         }
   }

   delete dirDownload;
}

/**
  * Search for a new file to ask hashes from 'peer'. The other peers are handled by their own notifications.
  */
void DownloadManager::peerNoLongerAskingForHashes(PM::IPeer* peer)
{
   L_DEBU(QString("A peer is free from asking for hashes: %1").arg(peer->toStringLog()));

   // The peer may have been asked again since it has been freed.
   if (!this->occupiedPeersAskingForHashes.isPeerFree(peer) || !this->downloadQueue.isAPeerSource(peer))
      return;

   // We can't use 'downloadsIndexedBySourcePeerID' because the order matters.
   DownloadQueue::ScanningIterator<IsDownloadable> i(this->downloadQueue);
   while (FileDownload* fileDownload = static_cast<FileDownload*>(i.next()))
      if (fileDownload->getPeerSource() == peer && !fileDownload->isStatusErroneous() && fileDownload->retrieveHashes())
         break;
}

/**
  * Search a directory to explore from 'peer' in the download queue. The other peers are handled by their own notifications.
  */
void DownloadManager::peerNoLongerAskingForEntries(PM::IPeer* peer)
{
   L_DEBU(QString("A peer is free from asking for entries: %1").arg(peer->toStringLog()));

   // The peer may have been asked again since it has been freed.
   if (!this->occupiedPeersAskingForEntries.isPeerFree(peer) || !this->downloadQueue.isAPeerSource(peer))
      return;

   DownloadQueue::ScanningIterator<IsADirectory> i(this->downloadQueue);
   while (DirDownload* dirDownload = static_cast<DirDownload*>(i.next()))
      if (dirDownload->getPeerSource() == peer && !dirDownload->isStatusErroneous() && dirDownload->retrieveEntries())
         break;
}

void DownloadManager::peerNoLongerDownloadingChunk(PM::IPeer* peer)
{
   L_DEBU(
      QString("A peer is free from downloading: %1, number of downloading thread: %2")
         .arg(peer->toStringLog())
         .arg(this->occupiedPeersDownloadingChunk.nbOccupiedPeers())
   );
   // A transfer may have just ended: persist its final bytes and status even when no transfer remains at the next save tick.
   this->setQueueChanged();
   this->scheduleScan();
}

/**
  * Ask for a scan of the queue, see 'scanTheQueue()'. It's done once the control returns to the event loop.
  * A scan can be asked many times in a row, for example by each download of a directory being expanded or by each
  * erroneous download being restarted: they are grouped into a single one, a scan per request would be quadratic.
  * The scan is thus never run from within the caller, which may be in the middle of changing its state.
  */
void DownloadManager::scheduleScan()
{
   if (this->scanPending)
      return;

   this->scanPending = true;
   QMetaObject::invokeMethod(this, &DownloadManager::scanTheQueue, Qt::QueuedConnection);
}

/**
  * Search a chunk to download.
  * Not called directly, see 'scheduleScan()'.
  */
void DownloadManager::scanTheQueue()
{
   // Reset first: a scan asked from here on, even by this one, has to be done.
   this->scanPending = false;

   // Each transfer occupies its own peer, from 'ChunkDownloader::startDownloading(..)' to 'ChunkDownloader::downloadingEnded()'.
   int numberOfDownloadThreadRunning = this->occupiedPeersDownloadingChunk.nbOccupiedPeers();
   if (numberOfDownloadThreadRunning >= NUMBER_OF_DOWNLOADER)
      return;

   L_DEBU("Scanning the queue . . .");

   QSharedPointer<ChunkDownloader> chunkDownloader;
   FileDownload* fileDownload = nullptr;

   // To know the number of peers not occupied that own at least one chunk in the queue.
   QSet<PM::IPeer*> linkedPeersNotOccupied = this->linkedPeers.getPeers();
   linkedPeersNotOccupied -= this->occupiedPeersDownloadingChunk.getOccupiedPeers();

   DownloadQueue::ScanningIterator<IsDownloadable> i(this->downloadQueue);

   while (numberOfDownloadThreadRunning < NUMBER_OF_DOWNLOADER && !linkedPeersNotOccupied.isEmpty())
   {
      if (chunkDownloader.isNull()) // We can ask many chunks to download from the same file.
         if (!(fileDownload = static_cast<FileDownload*>(i.next())))
            break;

      if (fileDownload->isStatusErroneous())
      {
         chunkDownloader.clear();
         continue;
      }

      chunkDownloader = fileDownload->getAChunkToDownload();

      if (chunkDownloader.isNull())
         continue;

      if (PM::IPeer* currentPeer = chunkDownloader->startDownloading(fileDownload->getDownloadedBytes()))
      {
         linkedPeersNotOccupied -= currentPeer;
         numberOfDownloadThreadRunning++;
      }
      else
      {
         // Unable to start this chunk, we go to the next file otherwise we would retry the same chunk endlessly.
         chunkDownloader.clear();
      }
   }

   L_DEBU("Scanning terminated");
}

/**
  * Restart all the erroneous downloads, each one is retried once per period.
  */
void DownloadManager::restartErroneousDownloads()
{
   // Taken first: a restarted download failing again puts itself back in the list, to be retried at the next period.
   // 'QPointer': a download removed from the queue while the others are restarted is skipped.
   QList<QPointer<Download>> downloads;
   for (Download* download : this->downloadQueue.takeErroneousDownloads())
      downloads << download;

   for (const auto& download : std::as_const(downloads))
      if (download && download->isStatusErroneous())
      {
         L_DEBU(QString("Restarting an erroneous download: %1").arg(Common::ProtoHelper::getPath(download->getLocalEntry())));
         download->start();
      }

   // A download still erroneous without having notified it again must not be forgotten.
   for (const auto& download : std::as_const(downloads))
      if (download && download->isStatusErroneous())
         this->downloadStatusBecomeErroneous(download);
}

/**
  * When a download status become erroneous a timer is activated. This will check
  * the erroneous downloads periodically.
  */
void DownloadManager::downloadStatusBecomeErroneous(Download* download)
{
   this->downloadQueue.setDownloadAsErroneous(download);

   if (!this->startErroneousDownloadTimer.isActive())
      this->startErroneousDownloadTimer.start();
}

/**
  * Load the queue, called once at the beginning of the program.
  * Will start the timer to save periodically the queue.
  */
void DownloadManager::loadQueueFromFile()
{
   Protos::Queue::Queue savedQueue = DownloadQueue::loadFromFile();

   for (int i = 0; i < savedQueue.entries_size(); i++)
   {
      const Protos::Queue::Queue_Entry& entry = savedQueue.entries(i);

      PM::IPeer* peerSource = this->peerManager->createPeer(entry.peer_source_id().hash(), QString::fromStdString(entry.peer_source_nick()));
      if (!peerSource)
      {
         L_WARN(QString("Skipping saved download %1: invalid source peer").arg(i));
         continue;
      }

      // Give the chunk hashes, known bytes and remote entry attributes to the cache file.
      this->fileManager->updateFromQueueEntry(entry);

      // Older versions kept the remote names of the non-root entries, see 'Utils::localName(..)'. A directory
      // download has nothing on disk yet and can be renamed, a file keeps its name to not lose its data.
      Protos::Common::Entry localEntry(entry.local_entry());
      if (localEntry.type() == Protos::Common::Entry::DIR && !localEntry.name().empty())
      {
         const QString name = Utils::portableName(QString::fromStdString(localEntry.name()));
         localEntry.set_name((name.isEmpty() ? QStringLiteral("_") : name).toStdString());
      }

      this->addDownload(
         entry.remote_entry(),
         localEntry,
         peerSource,
         entry.status()
      );
   }

   this->queueLoaded = true;
   this->saveTimer.start();
}

void DownloadManager::saveQueueToFile()
{
   // Chunk byte counts change without queue edits or new hashes. Checkpoint active transfers
   // at every save tick; their completion also marks the queue dirty for the final checkpoint.
   if (this->queueLoaded && (this->queueChanged || this->occupiedPeersDownloadingChunk.nbOccupiedPeers() > 0))
   {
      L_DEBU("Persisting queue . . .");

      // Keep failed checkpoints pending, including saves triggered only by active transfers.
      this->queueChanged = !this->downloadQueue.saveToFile();

      if (!this->queueChanged)
         L_DEBU("Persisting queue finished");
   }
}

/**
  * Called each time the queue is modified.
  */
void DownloadManager::setQueueChanged()
{
   this->queueChanged = true;
}

const quint32 DownloadManager::MIN_DOWNLOAD_THREAD_STACK_SIZE(64 * 1024);
