/********************************************************************\
 * gtest-cc-bill-cycle.cpp -- Unit tests for credit card billing    *
 * cycle KVP settings and Closed/Open/Future cycle calculations     *
 *                                                                  *
 * This program is free software; you can redistribute it and/or    *
 * modify it under the terms of the GNU General Public License as   *
 * published by the Free Software Foundation; either version 2 of   *
 * the License, or (at your option) any later version.              *
 *                                                                  *
 * This program is distributed in the hope that it will be useful,  *
 * but WITHOUT ANY WARRANTY; without even the implied warranty of   *
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the    *
 * GNU General Public License for more details.                     *
 *                                                                  *
 * You should have received a copy of the GNU General Public License*
 * along with this program; if not, contact:                        *
 *                                                                  *
 * Free Software Foundation           Voice:  +1-617-542-5942       *
 * 51 Franklin Street, Fifth Floor    Fax:    +1-617-542-2652       *
 * Boston, MA  02110-1301,  USA       gnu@gnu.org                   *
\********************************************************************/

#include <config.h>
#include <glib.h>

#include "dialog-cc-bill-payment.h"
#include "Account.h"
#include "Split.h"
#include "Transaction.h"
#include "gnc-commodity.h"
#include "gnc-date.h"
#include "gnc-numeric.hpp"

#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wcpp"
#include <gtest/gtest.h>
#pragma GCC diagnostic pop

namespace
{

Account*
create_account (QofBook *book, Account *parent, const char *name,
                GNCAccountType type, gnc_commodity *comm)
{
    Account *acc = xaccMallocAccount (book);
    xaccAccountBeginEdit (acc);
    xaccAccountSetName (acc, name);
    xaccAccountSetType (acc, type);
    xaccAccountSetCommodity (acc, comm);
    gnc_account_append_child (parent, acc);
    xaccAccountCommitEdit (acc);
    return acc;
}

GDate
make_gdate (int day, int month, int year)
{
    GDate d;
    g_date_set_dmy (&d, static_cast<GDateDay>(day),
                    static_cast<GDateMonth>(month),
                    static_cast<GDateYear>(year));
    return d;
}

void
expect_gdate_eq (const GDate &actual, int day, int month, int year)
{
    GDate expected = make_gdate (day, month, year);
    EXPECT_TRUE (g_date_valid (&actual));
    EXPECT_EQ (g_date_compare (&actual, &expected), 0);
}

Transaction*
add_two_split_txn (QofBook *book, Account *from_acc, Account *to_acc,
                   gnc_commodity *curr, GDate post_date,
                   gnc_numeric amt, const char *desc)
{
    Transaction *txn = xaccMallocTransaction (book);
    xaccTransBeginEdit (txn);
    xaccTransSetCurrency (txn, curr);
    xaccTransSetDatePostedGDate (txn, post_date);
    xaccTransSetDescription (txn, desc);

    Split *s1 = xaccMallocSplit (book);
    xaccTransAppendSplit (txn, s1);
    xaccAccountInsertSplit (from_acc, s1);
    gnc_numeric neg_amt = gnc_numeric_neg (amt);
    xaccSplitSetAmount (s1, neg_amt);
    xaccSplitSetValue (s1, neg_amt);

    Split *s2 = xaccMallocSplit (book);
    xaccTransAppendSplit (txn, s2);
    xaccAccountInsertSplit (to_acc, s2);
    xaccSplitSetAmount (s2, amt);
    xaccSplitSetValue (s2, amt);

    xaccTransCommitEdit (txn);
    return txn;
}

class CreditCardBillCycleTest : public ::testing::Test
{
protected:
    QofBook *m_book = nullptr;
    Account *m_root = nullptr;
    gnc_commodity_table *m_table = nullptr;
    gnc_commodity *m_brl = nullptr;
    Account *m_card = nullptr;
    Account *m_checking = nullptr;
    Account *m_expense = nullptr;

    void SetUp () override
    {
        qof_init ();
        qof_book_register ();
        gnc_commodity_table_register ();
        m_book = qof_book_new ();
        m_root = gnc_account_create_root (m_book);
        m_table = gnc_commodity_table_get_table (m_book);
        m_brl = gnc_commodity_table_lookup (m_table, GNC_COMMODITY_NS_CURRENCY, "BRL");
        ASSERT_NE (m_brl, nullptr);

        m_card = create_account (m_book, m_root, "Card A", ACCT_TYPE_CREDIT, m_brl);
        m_checking = create_account (m_book, m_root, "Checking", ACCT_TYPE_BANK, m_brl);
        m_expense = create_account (m_book, m_root, "Electronics", ACCT_TYPE_EXPENSE, m_brl);
    }

    void TearDown () override
    {
        qof_book_destroy (m_book);
        m_book = nullptr;
    }
};

TEST_F (CreditCardBillCycleTest, AccountKvpSetOverwriteAndClear)
{
    EXPECT_EQ (xaccAccountGetCreditClosingDay (m_card), 0);
    EXPECT_EQ (xaccAccountGetCreditDueDay (m_card), 0);

    xaccAccountSetCreditClosingDay (m_card, 10);
    xaccAccountSetCreditDueDay (m_card, 17);
    EXPECT_EQ (xaccAccountGetCreditClosingDay (m_card), 10);
    EXPECT_EQ (xaccAccountGetCreditDueDay (m_card), 17);

    xaccAccountSetCreditClosingDay (m_card, 25);
    xaccAccountSetCreditDueDay (m_card, 5);
    EXPECT_EQ (xaccAccountGetCreditClosingDay (m_card), 25);
    EXPECT_EQ (xaccAccountGetCreditDueDay (m_card), 5);

    xaccAccountSetCreditClosingDay (m_card, 0);
    xaccAccountSetCreditDueDay (m_card, 99);
    EXPECT_EQ (xaccAccountGetCreditClosingDay (m_card), 0);
    EXPECT_EQ (xaccAccountGetCreditDueDay (m_card), 0);
}

TEST_F (CreditCardBillCycleTest, RefDateOnOrAfterClosingDayAndFullPayment)
{
    xaccAccountSetCreditClosingDay (m_card, 10);
    xaccAccountSetCreditDueDay (m_card, 17);

    // Closed cycle: [2026-11-10 .. 2026-12-09], Due: 2026-12-17
    // Open cycle:   [2026-12-10 .. 2027-01-09], Due: 2027-01-17
    // Future:       >= 2027-01-10
    add_two_split_txn (m_book, m_card, m_expense, m_brl, make_gdate (15, 11, 2026),
                       gnc_numeric_create (50000, 100), "Closed purchase 1");
    add_two_split_txn (m_book, m_card, m_expense, m_brl, make_gdate (9, 12, 2026),
                       gnc_numeric_create (20000, 100), "Closed boundary purchase");
    // Refund on Expense account inside closed window (-50.00 -> card +50.00, expense -50.00)
    add_two_split_txn (m_book, m_expense, m_card, m_brl, make_gdate (1, 12, 2026),
                       gnc_numeric_create (5000, 100), "Closed refund");

    // Open cycle charge exactly on closing_day (2026-12-10)
    add_two_split_txn (m_book, m_card, m_expense, m_brl, make_gdate (10, 12, 2026),
                       gnc_numeric_create (30000, 100), "Open cycle start");
    // Future booked installment
    add_two_split_txn (m_book, m_card, m_expense, m_brl, make_gdate (10, 1, 2027),
                       gnc_numeric_create (15000, 100), "Future (02/03)");

    // Partial bill payment of 200.00 made on 2026-12-12
    add_two_split_txn (m_book, m_checking, m_card, m_brl, make_gdate (12, 12, 2026),
                       gnc_numeric_create (20000, 100), "Partial bill payment");

    GDate ref = make_gdate (13, 12, 2026);
    auto s = gnc_compute_cc_cycle_summary (m_card, ref);

    EXPECT_TRUE (s.cycle_configured);
    expect_gdate_eq (s.closed_start, 10, 11, 2026);
    expect_gdate_eq (s.closed_end, 9, 12, 2026);
    expect_gdate_eq (s.closed_due_date, 17, 12, 2026);
    expect_gdate_eq (s.open_start, 10, 12, 2026);
    expect_gdate_eq (s.open_end, 9, 1, 2027);
    expect_gdate_eq (s.open_due_date, 17, 1, 2027);

    // Closed charges = 500 + 200 - 50 = 650.00; remaining after 200 payment = 450.00
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (s.closed_cycle_charges), 650.0);
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (s.owed_at_close), 650.0);
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (s.payments_for_closed), 200.0);
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (s.closed_bill_remaining), 450.0);
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (s.open_bill_balance), 300.0);
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (s.future_booked_charges), 150.0);

    // Pay remaining 450.00 -> closed bill remaining becomes 0.00
    add_two_split_txn (m_book, m_checking, m_card, m_brl, make_gdate (17, 12, 2026),
                       gnc_numeric_create (45000, 100), "Remaining payment");
    auto s_paid = gnc_compute_cc_cycle_summary (m_card, ref);
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (s_paid.payments_for_closed), 650.0);
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (s_paid.closed_bill_remaining), 0.0);
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (s_paid.open_bill_balance), 300.0);
}

TEST_F (CreditCardBillCycleTest, RefDateBeforeClosingDayAndCrossMonthDue)
{
    // Closing 10, Due 17, ref 2026-12-05 -> closed [2026-10-10 .. 2026-11-09], open [2026-11-10 .. 2026-12-09]
    xaccAccountSetCreditClosingDay (m_card, 10);
    xaccAccountSetCreditDueDay (m_card, 17);
    add_two_split_txn (m_book, m_card, m_expense, m_brl, make_gdate (20, 10, 2026),
                       gnc_numeric_create (10000, 100), "Oct/Nov closed");
    add_two_split_txn (m_book, m_card, m_expense, m_brl, make_gdate (20, 11, 2026),
                       gnc_numeric_create (25000, 100), "Nov/Dec open");

    auto s1 = gnc_compute_cc_cycle_summary (m_card, make_gdate (5, 12, 2026));
    expect_gdate_eq (s1.closed_start, 10, 10, 2026);
    expect_gdate_eq (s1.closed_end, 9, 11, 2026);
    expect_gdate_eq (s1.closed_due_date, 17, 11, 2026);
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (s1.closed_bill_remaining), 100.0);
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (s1.open_bill_balance), 250.0);

    // Cross-month due date: closing 25, due 5, ref 2026-11-28
    xaccAccountSetCreditClosingDay (m_card, 25);
    xaccAccountSetCreditDueDay (m_card, 5);
    auto s2 = gnc_compute_cc_cycle_summary (m_card, make_gdate (28, 11, 2026));
    expect_gdate_eq (s2.closed_cutoff, 25, 11, 2026);
    expect_gdate_eq (s2.closed_due_date, 5, 12, 2026);
    expect_gdate_eq (s2.next_cutoff, 25, 12, 2026);
    expect_gdate_eq (s2.open_due_date, 5, 1, 2027);
}

TEST_F (CreditCardBillCycleTest, NonLeapFebruaryClamping)
{
    xaccAccountSetCreditClosingDay (m_card, 31);
    xaccAccountSetCreditDueDay (m_card, 10);

    // On 2026-03-01 (2026 is non-leap): March cutoff 31 > 1 -> closed cutoff is clamped Feb 28
    auto s = gnc_compute_cc_cycle_summary (m_card, make_gdate (1, 3, 2026));
    expect_gdate_eq (s.closed_start, 31, 1, 2026);
    expect_gdate_eq (s.closed_end, 27, 2, 2026);
    expect_gdate_eq (s.closed_cutoff, 28, 2, 2026);
    expect_gdate_eq (s.closed_due_date, 10, 3, 2026);
    expect_gdate_eq (s.open_end, 30, 3, 2026);
    expect_gdate_eq (s.next_cutoff, 31, 3, 2026);
}

TEST_F (CreditCardBillCycleTest, OverpaymentCarryoverAndUnconfiguredCard)
{
    // Unconfigured card: closing_day = 0
    add_two_split_txn (m_book, m_card, m_expense, m_brl, make_gdate (5, 12, 2026),
                       gnc_numeric_create (18000, 100), "Up to ref");
    add_two_split_txn (m_book, m_card, m_expense, m_brl, make_gdate (20, 1, 2027),
                       gnc_numeric_create (9000, 100), "Future");

    auto su = gnc_compute_cc_cycle_summary (m_card, make_gdate (13, 12, 2026));
    EXPECT_FALSE (su.cycle_configured);
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (su.closed_bill_remaining), 0.0);
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (su.open_bill_balance), 180.0);
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (su.future_booked_charges), 90.0);

    // Configure cycle C=10, D=17 and pay 250.00 against 180.00 owed -> 70.00 credit reduces open charges
    xaccAccountSetCreditClosingDay (m_card, 10);
    xaccAccountSetCreditDueDay (m_card, 17);
    add_two_split_txn (m_book, m_checking, m_card, m_brl, make_gdate (11, 12, 2026),
                       gnc_numeric_create (25000, 100), "Overpayment");
    add_two_split_txn (m_book, m_card, m_expense, m_brl, make_gdate (12, 12, 2026),
                       gnc_numeric_create (12000, 100), "Open charge");

    auto sc = gnc_compute_cc_cycle_summary (m_card, make_gdate (13, 12, 2026));
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (sc.closed_bill_remaining), 0.0);
    // 120.00 open charge - 70.00 excess payment credit = 50.00
    EXPECT_DOUBLE_EQ (gnc_numeric_to_double (sc.open_bill_balance), 50.0);
}

} // namespace
