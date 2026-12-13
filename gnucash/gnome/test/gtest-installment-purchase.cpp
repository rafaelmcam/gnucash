/********************************************************************\
 * gtest-installment-purchase.cpp -- Unit tests for                 *
 * dialog-installment-purchase                                      *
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

#include <string>
#include <vector>

#include "dialog-installment-purchase.h"
#include "Account.h"
#include "Split.h"
#include "Transaction.h"
#include "gnc-commodity.h"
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

class InstallmentPurchaseTest : public ::testing::Test
{
protected:
    QofBook *m_book = nullptr;
    Account *m_root = nullptr;
    gnc_commodity_table *m_table = nullptr;
    gnc_commodity *m_brl = nullptr;
    gnc_commodity *m_usd = nullptr;
    Account *m_card = nullptr;
    Account *m_expense = nullptr;
    Account *m_usd_expense = nullptr;

    void SetUp () override
    {
        qof_init ();
        qof_book_register ();
        gnc_commodity_table_register ();
        m_book = qof_book_new ();
        m_root = gnc_account_create_root (m_book);
        m_table = gnc_commodity_table_get_table (m_book);
        m_brl = gnc_commodity_table_lookup (m_table, GNC_COMMODITY_NS_CURRENCY, "BRL");
        m_usd = gnc_commodity_table_lookup (m_table, GNC_COMMODITY_NS_CURRENCY, "USD");
        ASSERT_NE (m_brl, nullptr);
        ASSERT_NE (m_usd, nullptr);

        m_card = create_account (m_book, m_root, "Cartao Nubank", ACCT_TYPE_CREDIT, m_brl);
        m_expense = create_account (m_book, m_root, "Eletronicos", ACCT_TYPE_EXPENSE, m_brl);
        m_usd_expense = create_account (m_book, m_root, "USD Expense", ACCT_TYPE_EXPENSE, m_usd);
    }

    void TearDown () override
    {
        qof_book_destroy (m_book);
        qof_close ();
    }
};

TEST_F (InstallmentPurchaseTest, CentDivisionAndRemainderPlacement)
{
    GncInstallmentSpec spec;
    spec.description = "  Fone Bluetooth  ";
    spec.amount = gnc_numeric_create (10000, 100); // R$ 100.00
    spec.amount_is_total = true;
    spec.num_installments = 3;
    spec.purchase_date = make_gdate (10, 5, 2026);
    spec.timing_mode = GncInstallmentTimingMode::SAME_MONTH;
    spec.remainder_on_first = true;

    std::string err;
    auto items = gnc_compute_installment_schedule (spec, 100, &err);
    ASSERT_TRUE (err.empty ()) << err;
    ASSERT_EQ (items.size (), 3u);
    EXPECT_EQ (items[0].description, "Fone Bluetooth (01/03)");
    EXPECT_EQ (items[1].description, "Fone Bluetooth (02/03)");
    EXPECT_EQ (items[2].description, "Fone Bluetooth (03/03)");
    EXPECT_EQ (items[0].amount.num, 3334);
    EXPECT_EQ (items[1].amount.num, 3333);
    EXPECT_EQ (items[2].amount.num, 3333);

    spec.remainder_on_first = false;
    items = gnc_compute_installment_schedule (spec, 100, &err);
    ASSERT_TRUE (err.empty ());
    EXPECT_EQ (items[0].amount.num, 3333);
    EXPECT_EQ (items[1].amount.num, 3333);
    EXPECT_EQ (items[2].amount.num, 3334);
}

TEST_F (InstallmentPurchaseTest, PerInstallmentMode)
{
    GncInstallmentSpec spec;
    spec.description = "Notebook";
    spec.amount = gnc_numeric_create (14990, 100); // R$ 149.90 each
    spec.amount_is_total = false;
    spec.num_installments = 10;
    spec.purchase_date = make_gdate (5, 4, 2026);

    std::string err;
    auto items = gnc_compute_installment_schedule (spec, 100, &err);
    ASSERT_TRUE (err.empty ());
    ASSERT_EQ (items.size (), 10u);
    int64_t sum = 0;
    for (const auto &it : items)
    {
        EXPECT_EQ (it.amount.num, 14990);
        sum += it.amount.num;
    }
    EXPECT_EQ (sum, 149900);
    EXPECT_EQ (items[0].description, "Notebook (01/10)");
    EXPECT_EQ (items[9].description, "Notebook (10/10)");
}

TEST_F (InstallmentPurchaseTest, MonthEndClampingWithoutDrift)
{
    GncInstallmentSpec spec;
    spec.description = "Monitor";
    spec.amount = gnc_numeric_create (40000, 100);
    spec.amount_is_total = true;
    spec.num_installments = 4;
    spec.purchase_date = make_gdate (31, 1, 2026);

    auto items = gnc_compute_installment_schedule (spec, 100, nullptr);
    ASSERT_EQ (items.size (), 4u);
    EXPECT_EQ (g_date_get_month (&items[0].post_date), G_DATE_JANUARY);
    EXPECT_EQ (g_date_get_day (&items[0].post_date), 31u);
    EXPECT_EQ (g_date_get_month (&items[1].post_date), G_DATE_FEBRUARY);
    EXPECT_EQ (g_date_get_day (&items[1].post_date), 28u);
    EXPECT_EQ (g_date_get_month (&items[2].post_date), G_DATE_MARCH);
    EXPECT_EQ (g_date_get_day (&items[2].post_date), 31u);
    EXPECT_EQ (g_date_get_month (&items[3].post_date), G_DATE_APRIL);
    EXPECT_EQ (g_date_get_day (&items[3].post_date), 30u);

    // Leap year check: 2028-01-31 + 1 month -> 2028-02-29
    GDate leap = gnc_installment_add_months_clamped (make_gdate (31, 1, 2028), 1);
    EXPECT_EQ (g_date_get_year (&leap), 2028u);
    EXPECT_EQ (g_date_get_month (&leap), G_DATE_FEBRUARY);
    EXPECT_EQ (g_date_get_day (&leap), 29u);
}

TEST_F (InstallmentPurchaseTest, TimingModesSameNextAndClosingDay)
{
    GncInstallmentSpec spec;
    spec.description = "Passagem";
    spec.amount = gnc_numeric_create (20000, 100);
    spec.num_installments = 2;
    spec.purchase_date = make_gdate (9, 6, 2026);
    spec.timing_mode = GncInstallmentTimingMode::BY_CLOSING_DAY;
    spec.closing_day = 10;

    // Day 9 < closing day 10 -> starts in June
    auto before = gnc_compute_installment_schedule (spec, 100, nullptr);
    ASSERT_EQ (before.size (), 2u);
    EXPECT_EQ (g_date_get_month (&before[0].post_date), G_DATE_JUNE);
    EXPECT_EQ (g_date_get_month (&before[1].post_date), G_DATE_JULY);

    // Day 10 >= closing day 10 -> starts in July
    spec.purchase_date = make_gdate (10, 6, 2026);
    auto on_day = gnc_compute_installment_schedule (spec, 100, nullptr);
    ASSERT_EQ (on_day.size (), 2u);
    EXPECT_EQ (g_date_get_month (&on_day[0].post_date), G_DATE_JULY);
    EXPECT_EQ (g_date_get_month (&on_day[1].post_date), G_DATE_AUGUST);

    // Explicit NEXT_MONTH
    spec.purchase_date = make_gdate (2, 12, 2026);
    spec.timing_mode = GncInstallmentTimingMode::NEXT_MONTH;
    auto next_yr = gnc_compute_installment_schedule (spec, 100, nullptr);
    ASSERT_EQ (next_yr.size (), 2u);
    EXPECT_EQ (g_date_get_year (&next_yr[0].post_date), 2027u);
    EXPECT_EQ (g_date_get_month (&next_yr[0].post_date), G_DATE_JANUARY);
}

TEST_F (InstallmentPurchaseTest, CreatesBalancedTransactionsInBook)
{
    GncInstallmentSpec spec;
    spec.card_account = m_card;
    spec.expense_account = m_expense;
    spec.description = "Geladeira";
    spec.notes = "Loja ABC";
    spec.amount = gnc_numeric_create (10000, 100); // R$ 100.00 in 3x
    spec.amount_is_total = true;
    spec.num_installments = 3;
    spec.purchase_date = make_gdate (15, 5, 2026);
    spec.timing_mode = GncInstallmentTimingMode::NEXT_MONTH;

    std::string err;
    auto txns = gnc_create_installment_transactions (m_book, spec, &err);
    ASSERT_TRUE (err.empty ()) << err;
    ASSERT_EQ (txns.size (), 3u);

    EXPECT_STREQ (xaccTransGetDescription (txns[0]), "Geladeira (01/03)");
    EXPECT_STREQ (xaccTransGetDescription (txns[2]), "Geladeira (03/03)");
    std::string notes0 = xaccTransGetNotes (txns[0]) ? xaccTransGetNotes (txns[0]) : "";
    EXPECT_NE (notes0.find ("Loja ABC"), std::string::npos);
    EXPECT_NE (notes0.find ("2026-05-15"), std::string::npos);

    for (Transaction *txn : txns)
        EXPECT_TRUE (xaccTransIsBalanced (txn));

    gnc_numeric card_bal = xaccAccountGetBalance (m_card);
    gnc_numeric exp_bal = xaccAccountGetBalance (m_expense);
    EXPECT_EQ (card_bal.num, -10000);
    EXPECT_EQ (card_bal.denom, 100);
    EXPECT_EQ (exp_bal.num, 10000);
    EXPECT_EQ (exp_bal.denom, 100);
}

TEST_F (InstallmentPurchaseTest, RejectsInvalidSpecs)
{
    GncInstallmentSpec spec;
    spec.card_account = m_card;
    spec.expense_account = m_expense;
    spec.description = "Teste";
    spec.amount = gnc_numeric_create (10000, 100);
    spec.num_installments = 1;
    spec.purchase_date = make_gdate (1, 1, 2026);

    std::string err;
    EXPECT_TRUE (gnc_create_installment_transactions (m_book, spec, &err).empty ());
    EXPECT_FALSE (err.empty ());

    spec.num_installments = 3;
    spec.expense_account = m_card;
    err.clear ();
    EXPECT_TRUE (gnc_create_installment_transactions (m_book, spec, &err).empty ());
    EXPECT_FALSE (err.empty ());

    spec.expense_account = m_usd_expense;
    err.clear ();
    EXPECT_TRUE (gnc_create_installment_transactions (m_book, spec, &err).empty ());
    EXPECT_FALSE (err.empty ());

    spec.expense_account = m_expense;
    spec.description = "   ";
    err.clear ();
    EXPECT_TRUE (gnc_create_installment_transactions (m_book, spec, &err).empty ());
    EXPECT_FALSE (err.empty ());
}

} // namespace
