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

#include <TransferRateCalculator.h>
using namespace Common;

#include <cstring>

#include <QMutexLocker>

/**
  * @class Common::TransferRateCalculator
  *
  * Compute an average value for a transfer rate in byte/s.
  * The period value is set in the header: PERIOD.
  * When some data are received or sent the method 'addData(..)' is called with the amount of data in bytes.
  * The current transfer rate can be retrieved with the method 'getTransferRate()'.
  * An instance of 'TransferRateCalculator' can be shared among several threads.
  *
  * It also keeps a history of the transfer rate, one sample per second for the last NB_SAVED_AVERAGED_RATE_SAMPLES seconds,
  * see 'getTransferRateAt(..)' and 'getTransferRatesRange(..)'.
  */

/**
  * Sample 0 of the history is the first second after the creation of this object.
  */
TransferRateCalculator::TransferRateCalculator()
{
   this->reset();
   memset(this->transferRateHistory, 0, sizeof(this->transferRateHistory));
   this->timerTransferRateHistory.start();
}

/**
  * Sample 0 of the history is the first second after the start of 'historyOrigin', which must be started.
  * Calculators created with the same origin have the same sample numbers. The samples before the creation are 0.
  */
TransferRateCalculator::TransferRateCalculator(const QElapsedTimer& historyOrigin)
   : timerTransferRateHistory(historyOrigin)
{
   Q_ASSERT(historyOrigin.isValid());
   this->reset();
   memset(this->transferRateHistory, 0, sizeof(this->transferRateHistory));
}

/**
  * An origin for the history, the same one for the whole process. It's started by the first call.
  */
QElapsedTimer TransferRateCalculator::sharedHistoryOrigin()
{
   static const QElapsedTimer origin = [] {
      QElapsedTimer timer;
      timer.start();
      return timer;
   }();
   return origin;
}

void TransferRateCalculator::addData(qint64 bytes)
{
   QMutexLocker locker(&this->mutex);

   if (bytes > 0)
      this->update(static_cast<quint64>(bytes));
}

/**
  * @return Rate in [B/s].
  */
quint64 TransferRateCalculator::getTransferRate()
{
   QMutexLocker locker(&this->mutex);   
   this->update(0);

   return this->computeTransferRate();
}

/**
  * @param n Sample number: sample 0 is the first second after the creation of this object or after the start
  *          of its history origin, see the constructors, then 1, 2, etc.
  *          The current sample (its value can still change) is the last one.
  * @return Rate in [B/s] of the given sample, 0 if it isn't recorded yet or not anymore.
  */
quint64 TransferRateCalculator::getTransferRateAt(quint64 n)
{
   QMutexLocker locker(&this->mutex);
   this->update(0);

   return this->getSavedTransferRate(n);
}

/**
  * Returns the transfer rates values from the given position and the position of the last value returned.
  * If the position is located before the smallest known position then from is equal to the smallest position.
  * If nb equals zero then the maximum of values is returned.
  * No value after the current sample is returned: 'nb' is reduced if needed.
  * @return The rates in [B/s] of the samples 'from' to the returned position, the oldest first.
  *         When no value is returned (from is after the current sample) the position is 'from - 1'.
  */
std::pair<QList<quint64>, quint64> TransferRateCalculator::getTransferRatesRange(quint64 from, int nb)
{
   QMutexLocker locker(&this->mutex);
   this->update(0);

   const quint64 last = this->transferRateHistoryLastSec;
   const quint64 first = last >= NB_SAVED_AVERAGED_RATE_SAMPLES ? last - NB_SAVED_AVERAGED_RATE_SAMPLES + 1 : 0;
   if (from < first)
      from = first;

   QList<quint64> rates;
   if (from > last) // 'from' > 0 here.
      return { rates, from - 1 };

   const quint64 to = nb > 0 ? qMin(last, from + nb - 1) : last;
   rates.reserve(to - from + 1);
   for (quint64 n = from; n <= to; n++)
      rates << this->transferRateHistory[n % NB_SAVED_AVERAGED_RATE_SAMPLES];

   return { rates, to };
}

void TransferRateCalculator::reset()
{
   QMutexLocker locker(&this->mutex);

   this->currentValue = 0;
   this->currentValuePos = 0;
   this->total = 0;
   this->t1 = 0;
   memset(this->values, 0, sizeof(this->values));
   this->timer.start();
}

void TransferRateCalculator::update(quint64 value)
{
   const qint64 t2 = this->timer.nsecsElapsed();
   if (t2 - this->t1 > PERIOD)
   {
      this->reset();
      this->currentValue = value;
      this->updateTransferRateHistory();
      return;
   }

   // Age existing data before recording the new bytes. They arrived now, so
   // they must not be spread over the time since the last add or rate query.
   while (this->t1 / D < t2 / D)
   {
      this->total -= this->values[this->currentValuePos];
      this->values[this->currentValuePos++] = this->currentValue;
      this->total += this->currentValue;

      if (this->currentValuePos == NB_VALUE)
         this->currentValuePos = 0;

      this->t1 += D - this->t1 % D;
      this->currentValue = 0;
   }

   this->currentValue += value;
   this->t1 = t2;

   this->updateTransferRateHistory();
}

void TransferRateCalculator::updateTransferRateHistory()
{
   const quint64 currentSec = this->timerTransferRateHistory.elapsed() / 1000;

   // The seconds between the last saved one and the current one had no update: their rate is set to 0.
   if (currentSec - this->transferRateHistoryLastSec >= NB_SAVED_AVERAGED_RATE_SAMPLES)
      memset(this->transferRateHistory, 0, sizeof(this->transferRateHistory));
   else
      for (quint64 sec = this->transferRateHistoryLastSec + 1; sec < currentSec; sec++)
         this->transferRateHistory[sec % NB_SAVED_AVERAGED_RATE_SAMPLES] = 0;

   this->transferRateHistoryLastSec = currentSec;
   this->transferRateHistory[currentSec % NB_SAVED_AVERAGED_RATE_SAMPLES] = this->computeTransferRate();
}

quint64 TransferRateCalculator::getSavedTransferRate(quint64 n) const
{
   // Not recorded yet, or already overwritten.
   if (n > this->transferRateHistoryLastSec || this->transferRateHistoryLastSec - n >= NB_SAVED_AVERAGED_RATE_SAMPLES)
      return 0;

   return this->transferRateHistory[n % NB_SAVED_AVERAGED_RATE_SAMPLES];
}
