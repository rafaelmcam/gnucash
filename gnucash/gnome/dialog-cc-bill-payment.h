/********************************************************************\
 * dialog-cc-bill-payment.h -- Credit card billing cycle computation,*
 * quick cycle setup, and one-click statement payment transfer      *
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

#ifndef DIALOG_CC_BILL_PAYMENT_H
#define DIALOG_CC_BILL_PAYMENT_H

#include <gtk/gtk.h>
#include "Account.h"

#ifdef __cplusplus
extern "C" {
#endif

/** Open the Pay Credit Card Bill dialog for @p card_account (or the first
 *  configured/active credit card account in the book if nullptr).
 */
void gnc_cc_bill_payment_dialog (GtkWindow *parent, Account *card_account);

/** Open the Pay Credit Card Bill dialog prefilled with an explicit amount,
 *  posting date, and/or description (falls back to computed cycle defaults
 *  when @p preset_amount <= 0, @p preset_date <= 0, or @p preset_desc is empty).
 */
void gnc_cc_bill_payment_dialog_with_preset (GtkWindow *parent,
                                             Account *card_account,
                                             gnc_numeric preset_amount,
                                             time64 preset_date,
                                             const char *preset_desc);

/** Open a focused dialog to configure @p card_account's closing and due days
 *  with a live preview of the resulting Closed and Open billing windows.
 */
void gnc_cc_cycle_config_dialog (GtkWindow *parent, Account *card_account);

/** Register custom report URL schemes ("gnc-cc-pay", "gnc-cc-cycle") so
 *  clicking action buttons in the Credit Card Installments report opens the
 *  native payment or cycle dialogs.
 */
void gnc_cc_urls_initialize (void);

#ifdef __cplusplus
}

#include "gnc-date.h"
#include "qof.h"

struct GncCreditCardCycleSummary
{
    bool cycle_configured = false;
    int closing_day = 0;
    int due_day = 0;

    GDate closed_start{};
    GDate closed_end{};
    GDate closed_cutoff{};
    GDate closed_due_date{};

    GDate open_start{};
    GDate open_end{};
    GDate next_cutoff{};
    GDate open_due_date{};

    gnc_numeric owed_at_close = gnc_numeric_zero ();
    gnc_numeric closed_cycle_charges = gnc_numeric_zero ();
    gnc_numeric payments_for_closed = gnc_numeric_zero ();
    gnc_numeric closed_bill_remaining = gnc_numeric_zero ();
    gnc_numeric open_cycle_charges = gnc_numeric_zero ();
    gnc_numeric open_bill_balance = gnc_numeric_zero ();
    gnc_numeric future_booked_charges = gnc_numeric_zero ();
};

/** Compute Closed / Open / Future statement balances and dates for @p card_account
 *  relative to @p ref_date. Uses exact account SCU integer arithmetic and
 *  calendar-day cutoffs.
 */
GncCreditCardCycleSummary
gnc_compute_cc_cycle_summary (const Account *card_account, GDate ref_date);

#endif /* __cplusplus */

#endif /* DIALOG_CC_BILL_PAYMENT_H */
