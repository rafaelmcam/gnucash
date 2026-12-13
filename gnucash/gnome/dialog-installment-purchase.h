/********************************************************************\
 * dialog-installment-purchase.h -- Create credit card installment  *
 * purchase transactions across future billing months               *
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

#ifndef DIALOG_INSTALLMENT_PURCHASE_H
#define DIALOG_INSTALLMENT_PURCHASE_H

#include <gtk/gtk.h>
#include "Account.h"

#ifdef __cplusplus
extern "C" {
#endif

/** Open the Credit Card Installment Purchase dialog.
 *  @param parent Parent window (nullable)
 *  @param initial_account Currently active Credit Card or Expense account (nullable)
 */
void gnc_installment_purchase_dialog (GtkWindow *parent, Account *initial_account);

#ifdef __cplusplus
}

#include <string>
#include <vector>
#include "Transaction.h"
#include "qof.h"

enum class GncInstallmentTimingMode
{
    SAME_MONTH = 0,
    NEXT_MONTH = 1,
    BY_CLOSING_DAY = 2
};

struct GncInstallmentSpec
{
    Account *card_account = nullptr;
    Account *expense_account = nullptr;
    std::string description;
    std::string notes;
    gnc_numeric amount = gnc_numeric_zero ();
    bool amount_is_total = true;
    int num_installments = 2;
    GDate purchase_date{};
    GncInstallmentTimingMode timing_mode = GncInstallmentTimingMode::SAME_MONTH;
    int closing_day = 10;
    bool remainder_on_first = true;
};

struct GncInstallmentItem
{
    int index = 1;
    int total_count = 1;
    GDate post_date{};
    std::string description;
    gnc_numeric amount = gnc_numeric_zero ();
};

/** Add @p months_delta months to @p base_date, clamping day to the target
 *  month's length so month-end dates never drift cumulatively.
 */
GDate gnc_installment_add_months_clamped (GDate base_date, int months_delta);

/** Compute the schedule of installments (dates, numbered descriptions, and
 *  exact SCU-aligned amounts). Returns an empty vector and sets @p err_out on
 *  invalid inputs.
 */
std::vector<GncInstallmentItem>
gnc_compute_installment_schedule (const GncInstallmentSpec &spec,
                                  int scu,
                                  std::string *err_out = nullptr);

/** Validate @p spec against @p book and persist one 2-split Transaction per
 *  installment (card split negative, expense split positive).
 */
std::vector<Transaction*>
gnc_create_installment_transactions (QofBook *book,
                                     const GncInstallmentSpec &spec,
                                     std::string *err_out = nullptr);

#endif /* __cplusplus */

#endif /* DIALOG_INSTALLMENT_PURCHASE_H */
