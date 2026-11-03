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

#include <QList>

namespace UM
{
   class IChunksUploader;

   class IUploadManager
   {
   public:
      virtual ~IUploadManager() {}

      /**
        * The returned uploaders belong to the upload manager, the pointers are only valid until the control
        * returns to the event loop: a finished upload is deleted once it times out.
        */
      virtual QList<IChunksUploader*> getChunksUploaders() const = 0;

      /**
        * @return The current upload rate in [Byte/s].
        */
      virtual quint64 getUploadRate() = 0;

      /**
        * Returns the upload rates values from the given position and the position of the last value returned.
        * If the position is located before the smallest known position then all the known values are given.
        * One sample per second, the last one is the current second: its value can still change.
        * The sample numbers are the same as the ones of 'DM::IDownloadManager::getDownloadRatesFrom(..)'.
        * See 'Common::TransferRateCalculator::getTransferRatesRange(..)'.
        * @return in [Byte/s].
        */
      virtual std::pair<QList<quint64>, quint64> getUploadRatesFrom(quint64 from) = 0;
   };
}
