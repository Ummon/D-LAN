#include <QTest>

#include <Common/TransferRateCalculator.h>

class TransferRateCalculatorTests : public QObject
{
   Q_OBJECT

private slots:
   void burstAfterIdle_data()
   {
      QTest::addColumn<int>("idleMs");
      QTest::newRow("within averaging period") << 1200;
      QTest::newRow("beyond averaging period") << 3200;
   }

   void burstAfterIdle()
   {
      QFETCH(int, idleMs);
      Common::TransferRateCalculator unpolled;
      Common::TransferRateCalculator polled;
      QCOMPARE(unpolled.getTransferRate(), quint64(0));
      QCOMPARE(polled.getTransferRate(), quint64(0));

      QTest::qSleep(idleMs);
      // Reading the rate immediately before the same transfer must not change
      // how long its bytes remain in the three-second averaging window.
      QCOMPARE(polled.getTransferRate(), quint64(0));
      unpolled.addData(30029);
      polled.addData(30029);

      // Allow the current 100 ms bucket to close before checking the rate.
      QTest::qSleep(150);
      QCOMPARE(unpolled.getTransferRate(), quint64(10009));
      QCOMPARE(polled.getTransferRate(), quint64(10009));

      QTest::qSleep(2000);
      QCOMPARE(unpolled.getTransferRate(), quint64(10009));
      QCOMPARE(polled.getTransferRate(), quint64(10009));

      QTest::qSleep(1100);
      QCOMPARE(unpolled.getTransferRate(), quint64(0));
      QCOMPARE(polled.getTransferRate(), quint64(0));
   }

   /**
     * Neither the amount added at once nor the rate is limited to 32 bits.
     */
   void rateBeyond32Bits()
   {
      Common::TransferRateCalculator calculator;
      calculator.addData(Q_INT64_C(30000000000)); // 10 GB/s over the three-second averaging window.

      // Allow the current 100 ms bucket to close before checking the rate.
      QTest::qSleep(150);
      QCOMPARE(calculator.getTransferRate(), quint64(10000000000));
   }

   /**
     * One sample per second, numbered from the creation, the oldest first. Seconds without any update and
     * samples not recorded yet are 0, and the sample saved just before a gap is kept.
     */
   void history()
   {
      using Rates = QList<quint64>;
      using Range = std::pair<Rates, quint64>; // Rates and position of the last one.
      Common::TransferRateCalculator calculator;
      calculator.addData(30000);

      QTest::qSleep(150); // Sample 0.
      QCOMPARE(calculator.getTransferRateAt(0), quint64(10000));
      QCOMPARE(calculator.getTransferRateAt(1), quint64(0)); // Not recorded yet.
      QCOMPARE(calculator.getTransferRatesRange(0, 3), Range({ 10000 }, 0)); // Only up to the current sample.
      QCOMPARE(calculator.getTransferRatesRange(1), Range({}, 0));

      QTest::qSleep(2500); // Sample 2, sample 1 had no update.
      QCOMPARE(calculator.getTransferRatesRange(0), Range({ 10000, 0, 10000 }, 2));
      QCOMPARE(calculator.getTransferRatesRange(1, 1), Range({ 0 }, 1));

      QTest::qSleep(2000); // Sample 4, the data has left the averaging window.
      QCOMPARE(calculator.getTransferRatesRange(0, 5), Range({ 10000, 0, 10000, 0, 0 }, 4));
      QCOMPARE(calculator.getTransferRatesRange(3), Range({ 0, 0 }, 4));

      QTest::qSleep(3500); // Sample 8, idle for longer than the averaging period.
      QCOMPARE(calculator.getTransferRateAt(2), quint64(10000));
      QCOMPARE(calculator.getTransferRatesRange(0), Range({ 10000, 0, 10000, 0, 0, 0, 0, 0, 0 }, 8));
      QCOMPARE(calculator.getTransferRatesRange(1, 3), Range({ 0, 10000, 0 }, 3));
      QCOMPARE(calculator.getTransferRatesRange(9), Range({}, 8));
      QCOMPARE(calculator.getTransferRatesRange(20), Range({}, 19));
      QCOMPARE(calculator.getTransferRateAt(20 * 60), quint64(0));
   }

   /**
     * Calculators created with the same origin have the same sample numbers, whenever they are created.
     * The samples before the creation are 0.
     */
   void sharedHistoryOrigin()
   {
      using Range = std::pair<QList<quint64>, quint64>;
      QVERIFY(Common::TransferRateCalculator::sharedHistoryOrigin().isValid());
      QVERIFY(Common::TransferRateCalculator::sharedHistoryOrigin() == Common::TransferRateCalculator::sharedHistoryOrigin());

      QElapsedTimer origin;
      origin.start();
      Common::TransferRateCalculator first(origin);

      QTest::qSleep(1200);
      Common::TransferRateCalculator second(origin);
      second.addData(30000);

      QTest::qSleep(150); // Sample 1.
      QCOMPARE(first.getTransferRatesRange(0), Range({ 0, 0 }, 1));
      QCOMPARE(second.getTransferRatesRange(0), Range({ 0, 10000 }, 1));
   }
};

QTEST_GUILESS_MAIN(TransferRateCalculatorTests)
#include "TransferRateCalculatorTests.moc"
