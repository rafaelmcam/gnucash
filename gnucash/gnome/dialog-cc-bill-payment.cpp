/********************************************************************\
 * dialog-cc-bill-payment.cpp -- Credit card billing cycle engine,  *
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

#include <config.h>

#include <gtk/gtk.h>
#include <glib/gi18n.h>

#include <algorithm>
#include <cerrno>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <sstream>
#include <string>
#include <unordered_map>

#include "Account.h"
#include "Split.h"
#include "Transaction.h"
#include "dialog-cc-bill-payment.h"
#include "dialog-transfer.h"
#include "gnc-engine.h"
#include "gnc-gui-query.h"
#include "gnc-html.h"
#include "gnc-numeric.hpp"
#include "gnc-session.h"
#include "gnc-ui-util.h"
#include "gnc-ui.h"

#define URL_TYPE_CC_PAY   "cc-pay"
#define URL_TYPE_CC_CYCLE "cc-cycle"

namespace
{

constexpr const char* CC_PAYMENT_ASSOC_TAG = "cc-payment";

GDate
clamp_ym_day (int year, int month1_based, int day)
{
    int tot = year * 12 + (month1_based - 1);
    int y = tot / 12;
    int m0 = tot % 12;
    if (m0 < 0)
    {
        m0 += 12;
        --y;
    }
    GDate result;
    g_date_clear (&result, 1);
    if (y < 1)
        return result;
    auto gm = static_cast<GDateMonth>(m0 + 1);
    auto gy = static_cast<GDateYear>(y);
    guint8 max_day = g_date_get_days_in_month (gm, gy);
    guint8 clamped = static_cast<guint8>(std::clamp (day, 1, static_cast<int>(max_day)));
    g_date_set_dmy (&result, clamped, gm, gy);
    return result;
}

GDate
date_minus_one_day (GDate d)
{
    if (g_date_valid (&d))
        g_date_subtract_days (&d, 1);
    return d;
}

GDate
compute_due_date_for_cutoff (GDate cutoff, int closing_day, int due_day)
{
    GDate empty;
    g_date_clear (&empty, 1);
    if (!g_date_valid (&cutoff) || closing_day <= 0 || due_day <= 0)
        return empty;
    int cy = static_cast<int>(g_date_get_year (&cutoff));
    int cm = static_cast<int>(g_date_get_month (&cutoff));
    if (due_day > closing_day)
        return clamp_ym_day (cy, cm, due_day);
    return clamp_ym_day (cy, cm + 1, due_day);
}

std::string
format_gdate_iso (GDate d)
{
    if (!g_date_valid (&d))
        return {};
    char buf[16];
    std::snprintf (buf, sizeof (buf), "%04u-%02u-%02u",
                   static_cast<unsigned>(g_date_get_year (&d)),
                   static_cast<unsigned>(g_date_get_month (&d)),
                   static_cast<unsigned>(g_date_get_day (&d)));
    return std::string (buf);
}

std::string
format_gdate_ym (GDate d)
{
    if (!g_date_valid (&d))
        return {};
    char buf[16];
    std::snprintf (buf, sizeof (buf), "%04u-%02u",
                   static_cast<unsigned>(g_date_get_year (&d)),
                   static_cast<unsigned>(g_date_get_month (&d)));
    return std::string (buf);
}

bool
is_card_like (const Account *acc)
{
    if (!acc)
        return false;
    auto t = xaccAccountGetType (acc);
    return t == ACCT_TYPE_CREDIT || t == ACCT_TYPE_LIABILITY;
}

Account*
find_default_card_account (QofBook *book)
{
    if (!book)
        return nullptr;
    Account *root = gnc_book_get_root_account (book);
    if (!root)
        return nullptr;
    GList *desc = gnc_account_get_descendants_sorted (root);
    Account *first_configured = nullptr;
    Account *first_credit = nullptr;
    for (GList *n = desc; n; n = n->next)
    {
        auto *acc = static_cast<Account*>(n->data);
        if (!acc || xaccAccountGetType (acc) != ACCT_TYPE_CREDIT ||
            xaccAccountGetPlaceholder (acc) || xaccAccountGetHidden (acc))
            continue;
        if (!first_credit)
            first_credit = acc;
        if (xaccAccountGetCreditClosingDay (acc) > 0)
        {
            first_configured = acc;
            break;
        }
    }
    g_list_free (desc);
    return first_configured ? first_configured : first_credit;
}

Account*
find_default_payment_source (QofBook *book, const Account *card)
{
    if (!book || !card)
        return nullptr;

    Account *assoc = xaccAccountGetAssociatedAccount (card, CC_PAYMENT_ASSOC_TAG);
    if (assoc && assoc != card && !xaccAccountGetPlaceholder (assoc) && !xaccAccountGetHidden (assoc))
        return assoc;

    Account *root = gnc_book_get_root_account (book);
    if (!root)
        return nullptr;
    gnc_commodity *card_curr = xaccAccountGetCommodity (card);
    GList *desc = gnc_account_get_descendants_sorted (root);
    Account *first_cash = nullptr;
    Account *found = nullptr;
    for (GList *n = desc; n; n = n->next)
    {
        auto *acc = static_cast<Account*>(n->data);
        if (!acc || acc == card || xaccAccountGetPlaceholder (acc) || xaccAccountGetHidden (acc))
            continue;
        if (card_curr && !gnc_commodity_equiv (xaccAccountGetCommodity (acc), card_curr))
            continue;
        auto t = xaccAccountGetType (acc);
        if (t == ACCT_TYPE_BANK)
        {
            found = acc;
            break;
        }
        if (t == ACCT_TYPE_CASH && !first_cash)
            first_cash = acc;
    }
    g_list_free (desc);
    return found ? found : first_cash;
}

bool
txn_has_expense_other_split (Transaction *txn, const Split *card_split)
{
    if (!txn)
        return false;
    for (GList *n = xaccTransGetSplitList (txn); n; n = n->next)
    {
        auto *os = static_cast<Split*>(n->data);
        if (!os || os == card_split)
            continue;
        Account *oa = xaccSplitGetAccount (os);
        if (oa && xaccAccountGetType (oa) == ACCT_TYPE_EXPENSE)
            return true;
    }
    return false;
}

struct CCPaymentCbCtx
{
    GncGUID card_guid;
};

void
on_cc_payment_txn_created (Transaction *new_trans, gpointer user_data)
{
    auto *ctx = static_cast<CCPaymentCbCtx*>(user_data);
    if (!ctx)
        return;
    if (!new_trans)
    {
        delete ctx;
        return;
    }
    QofBook *book = qof_instance_get_book (QOF_INSTANCE (new_trans));
    Account *card = xaccAccountLookup (&ctx->card_guid, book);
    if (!card)
        return;

    Account *from_acct = nullptr;
    for (GList *n = xaccTransGetSplitList (new_trans); n; n = n->next)
    {
        auto *s = static_cast<Split*>(n->data);
        Account *a = s ? xaccSplitGetAccount (s) : nullptr;
        if (a && a != card && gnc_numeric_negative_p (xaccSplitGetValue (s)))
        {
            from_acct = a;
            break;
        }
    }
    if (from_acct && !xaccAccountGetPlaceholder (from_acct))
        xaccAccountSetAssociatedAccount (card, CC_PAYMENT_ASSOC_TAG, from_acct);
}

std::unordered_map<std::string, std::string>
parse_url_params (const char *location)
{
    std::unordered_map<std::string, std::string> out;
    if (!location)
        return out;
    std::string s (location);
    size_t pos = 0;
    while (pos < s.size ())
    {
        size_t amp = s.find ('&', pos);
        std::string pair = (amp == std::string::npos) ? s.substr (pos) : s.substr (pos, amp - pos);
        size_t eq = pair.find ('=');
        if (eq != std::string::npos && eq > 0)
        {
            std::string key = pair.substr (0, eq);
            std::string val = pair.substr (eq + 1);
            if (!out.count (key))
                out.emplace (std::move (key), std::move (val));
        }
        if (amp == std::string::npos)
            break;
        pos = amp + 1;
    }
    return out;
}

bool
parse_rational_numeric (const std::string &s, gnc_numeric *out)
{
    if (!out || s.empty ())
        return false;
    size_t slash = s.find ('/');
    if (slash == std::string::npos || slash == 0 || slash + 1 >= s.size ())
        return false;
    errno = 0;
    char *end1 = nullptr;
    int64_t num = std::strtoll (s.substr (0, slash).c_str (), &end1, 10);
    if (errno != 0 || !end1 || *end1 != '\0')
        return false;
    errno = 0;
    char *end2 = nullptr;
    int64_t denom = std::strtoll (s.substr (slash + 1).c_str (), &end2, 10);
    if (errno != 0 || !end2 || *end2 != '\0' || denom <= 0)
        return false;
    *out = gnc_numeric_create (num, denom);
    return gnc_numeric_check (*out) == GNC_ERROR_OK;
}

bool
parse_iso_gdate (const std::string &iso, GDate *out)
{
    if (!out || iso.size () != 10 || iso[4] != '-' || iso[7] != '-')
        return false;
    int y = std::atoi (iso.substr (0, 4).c_str ());
    int m = std::atoi (iso.substr (5, 2).c_str ());
    int d = std::atoi (iso.substr (8, 2).c_str ());
    if (y < 1 || m < 1 || m > 12 || d < 1 || d > 31)
        return false;
    if (!g_date_valid_dmy (static_cast<GDateDay>(d),
                           static_cast<GDateMonth>(m),
                           static_cast<GDateYear>(y)))
        return false;
    g_date_set_dmy (out,
                    static_cast<GDateDay>(d),
                    static_cast<GDateMonth>(m),
                    static_cast<GDateYear>(y));
    return true;
}

struct CycleDialogState
{
    Account *card = nullptr;
    GtkWidget *dialog = nullptr;
    GtkWidget *closing_spin = nullptr;
    GtkWidget *due_spin = nullptr;
    GtkWidget *preview_label = nullptr;
};

void
update_cycle_dialog_preview (CycleDialogState *st)
{
    if (!st || !st->preview_label)
        return;

    int cday = gtk_spin_button_get_value_as_int (GTK_SPIN_BUTTON (st->closing_spin));
    int dday = gtk_spin_button_get_value_as_int (GTK_SPIN_BUTTON (st->due_spin));

    if (cday <= 0)
    {
        gtk_label_set_text (GTK_LABEL (st->preview_label),
                            _("Cycle unset (0): report treats all posted transactions up to today as open balance."));
        return;
    }

    GDate today;
    g_date_clear (&today, 1);
    g_date_set_time_t (&today, gnc_time (nullptr));

    int Y = static_cast<int>(g_date_get_year (&today));
    int M = static_cast<int>(g_date_get_month (&today));
    GDate close_this_m = clamp_ym_day (Y, M, cday);
    GDate closed_cutoff, prev_cutoff, next_cutoff;
    if (g_date_compare (&today, &close_this_m) >= 0)
    {
        closed_cutoff = close_this_m;
        prev_cutoff = clamp_ym_day (Y, M - 1, cday);
        next_cutoff = clamp_ym_day (Y, M + 1, cday);
    }
    else
    {
        closed_cutoff = clamp_ym_day (Y, M - 1, cday);
        prev_cutoff = clamp_ym_day (Y, M - 2, cday);
        next_cutoff = close_this_m;
    }

    GDate closed_end = date_minus_one_day (closed_cutoff);
    GDate open_end = date_minus_one_day (next_cutoff);
    GDate closed_due = compute_due_date_for_cutoff (closed_cutoff, cday, dday);
    GDate open_due = compute_due_date_for_cutoff (next_cutoff, cday, dday);

    std::ostringstream oss;
    oss << _("Closed statement") << ": " << format_gdate_iso (prev_cutoff) << " → " << format_gdate_iso (closed_end);
    if (g_date_valid (&closed_due))
        oss << " (" << _("Due") << ": " << format_gdate_iso (closed_due) << ")";
    oss << "\n" << _("Open statement") << ": " << format_gdate_iso (closed_cutoff) << " → " << format_gdate_iso (open_end);
    if (g_date_valid (&open_due))
        oss << " (" << _("Due") << ": " << format_gdate_iso (open_due) << ")";

    gtk_label_set_text (GTK_LABEL (st->preview_label), oss.str ().c_str ());
}

void
on_cycle_spin_changed (GtkSpinButton*, gpointer data)
{
    update_cycle_dialog_preview (static_cast<CycleDialogState*>(data));
}

gboolean
cc_pay_url_cb (const char *location, const char*, gboolean, GNCURLResult *result)
{
    g_return_val_if_fail (location != nullptr, FALSE);
    g_return_val_if_fail (result != nullptr, FALSE);
    result->load_to_stream = FALSE;

    auto params = parse_url_params (location);
    auto it = params.find ("acct-guid");
    if (it == params.end ())
    {
        result->error_message = g_strdup_printf (_("Missing credit card GUID in URL: %s"), location);
        return FALSE;
    }

    GncGUID guid;
    if (!string_to_guid (it->second.c_str (), &guid))
    {
        result->error_message = g_strdup_printf (_("Invalid credit card GUID: %s"), it->second.c_str ());
        return FALSE;
    }

    Account *card = xaccAccountLookup (&guid, gnc_get_current_book ());
    if (!card)
    {
        result->error_message = g_strdup_printf (_("Credit card account not found: %s"), it->second.c_str ());
        return FALSE;
    }

    gnc_numeric preset_amt = gnc_numeric_zero ();
    auto amt_it = params.find ("amount");
    if (amt_it != params.end ())
    {
        gnc_numeric parsed = gnc_numeric_zero ();
        if (parse_rational_numeric (amt_it->second, &parsed) &&
            gnc_numeric_positive_p (parsed))
        {
            preset_amt = parsed;
        }
    }

    time64 preset_date = 0;
    auto date_it = params.find ("date");
    if (date_it != params.end ())
    {
        GDate d;
        g_date_clear (&d, 1);
        if (parse_iso_gdate (date_it->second, &d))
            preset_date = gdate_to_time64 (d);
    }

    std::string preset_desc;
    auto lbl_it = params.find ("label");
    if (lbl_it != params.end () && !lbl_it->second.empty ())
    {
        const char *cname = xaccAccountGetName (card);
        preset_desc = std::string (_("Credit Card Bill Payment")) + " — " +
                      (cname ? cname : "") + " (" + lbl_it->second + ")";
    }

    gnc_cc_bill_payment_dialog_with_preset (result->parent, card, preset_amt, preset_date,
                                            preset_desc.empty () ? nullptr : preset_desc.c_str ());
    return TRUE;
}

gboolean
cc_cycle_url_cb (const char *location, const char*, gboolean, GNCURLResult *result)
{
    g_return_val_if_fail (location != nullptr, FALSE);
    g_return_val_if_fail (result != nullptr, FALSE);
    result->load_to_stream = FALSE;

    auto params = parse_url_params (location);
    auto it = params.find ("acct-guid");
    if (it == params.end ())
    {
        result->error_message = g_strdup_printf (_("Missing credit card GUID in URL: %s"), location);
        return FALSE;
    }

    GncGUID guid;
    if (!string_to_guid (it->second.c_str (), &guid))
    {
        result->error_message = g_strdup_printf (_("Invalid credit card GUID: %s"), it->second.c_str ());
        return FALSE;
    }

    Account *card = xaccAccountLookup (&guid, gnc_get_current_book ());
    if (!card)
    {
        result->error_message = g_strdup_printf (_("Credit card account not found: %s"), it->second.c_str ());
        return FALSE;
    }

    gnc_cc_cycle_config_dialog (result->parent, card);
    return TRUE;
}

} // namespace

GncCreditCardCycleSummary
gnc_compute_cc_cycle_summary (const Account *card_account, GDate ref_date)
{
    GncCreditCardCycleSummary out;
    if (!card_account || !g_date_valid (&ref_date))
        return out;

    gnc_commodity *curr = xaccAccountGetCommodity (card_account);
    int scu = curr ? std::max (1, gnc_commodity_get_fraction (curr)) : 100;
    auto mk_num = [scu](int64_t units) -> gnc_numeric {
        return gnc_numeric_create (units, scu);
    };

    int closing_day = xaccAccountGetCreditClosingDay (card_account);
    int due_day = xaccAccountGetCreditDueDay (card_account);
    out.closing_day = closing_day;
    out.due_day = due_day;
    out.cycle_configured = (closing_day >= 1 && closing_day <= 31);

    GList *splits = xaccAccountGetSplitList (card_account);

    if (!out.cycle_configured)
    {
        int64_t up_to_ref_signed = 0;
        int64_t future_charges = 0;
        for (GList *n = splits; n; n = n->next)
        {
            auto *s = static_cast<Split*>(n->data);
            Transaction *txn = s ? xaccSplitGetParent (s) : nullptr;
            if (!txn)
                continue;
            GDate sdate = time64_to_gdate (xaccTransGetDate (txn));
            if (!g_date_valid (&sdate))
                continue;
            gnc_numeric val = gnc_numeric_convert (xaccSplitGetValue (s), scu, GNC_HOW_RND_ROUND_HALF_UP);
            if (gnc_numeric_check (val) != GNC_ERROR_OK)
                continue;
            int64_t u = val.num;
            bool is_bill_payment = (u > 0) && !txn_has_expense_other_split (txn, s);

            if (g_date_compare (&sdate, &ref_date) <= 0)
            {
                up_to_ref_signed += u;
            }
            else if (!is_bill_payment)
            {
                future_charges += (-u);
            }
        }
        out.open_bill_balance = mk_num (std::max<int64_t>(0, -up_to_ref_signed));
        out.future_booked_charges = mk_num (std::max<int64_t>(0, future_charges));
        out.owed_at_close = mk_num (0);
        out.closed_cycle_charges = mk_num (0);
        out.payments_for_closed = mk_num (0);
        out.closed_bill_remaining = mk_num (0);
        out.open_cycle_charges = out.open_bill_balance;
        return out;
    }

    int Y = static_cast<int>(g_date_get_year (&ref_date));
    int M = static_cast<int>(g_date_get_month (&ref_date));
    GDate close_this_month = clamp_ym_day (Y, M, closing_day);
    GDate prev_cutoff, closed_cutoff, next_cutoff;
    if (g_date_compare (&ref_date, &close_this_month) >= 0)
    {
        closed_cutoff = close_this_month;
        prev_cutoff = clamp_ym_day (Y, M - 1, closing_day);
        next_cutoff = clamp_ym_day (Y, M + 1, closing_day);
    }
    else
    {
        closed_cutoff = clamp_ym_day (Y, M - 1, closing_day);
        prev_cutoff = clamp_ym_day (Y, M - 2, closing_day);
        next_cutoff = close_this_month;
    }

    out.closed_start = prev_cutoff;
    out.closed_end = date_minus_one_day (closed_cutoff);
    out.closed_cutoff = closed_cutoff;
    out.closed_due_date = compute_due_date_for_cutoff (closed_cutoff, closing_day, due_day);

    out.open_start = closed_cutoff;
    out.open_end = date_minus_one_day (next_cutoff);
    out.next_cutoff = next_cutoff;
    out.open_due_date = compute_due_date_for_cutoff (next_cutoff, closing_day, due_day);

    int64_t before_closed_cutoff_signed = 0;
    int64_t closed_charges = 0;
    int64_t closed_payments = 0;
    int64_t open_charges = 0;
    int64_t future_charges = 0;

    for (GList *n = splits; n; n = n->next)
    {
        auto *s = static_cast<Split*>(n->data);
        Transaction *txn = s ? xaccSplitGetParent (s) : nullptr;
        if (!txn)
            continue;
        GDate sdate = time64_to_gdate (xaccTransGetDate (txn));
        if (!g_date_valid (&sdate))
            continue;
        gnc_numeric val = gnc_numeric_convert (xaccSplitGetValue (s), scu, GNC_HOW_RND_ROUND_HALF_UP);
        if (gnc_numeric_check (val) != GNC_ERROR_OK)
            continue;
        int64_t u = val.num;
        bool is_bill_payment = (u > 0) && !txn_has_expense_other_split (txn, s);

        if (g_date_compare (&sdate, &closed_cutoff) < 0)
        {
            before_closed_cutoff_signed += u;
            if (!is_bill_payment && g_date_compare (&sdate, &prev_cutoff) >= 0)
                closed_charges += (-u);
        }
        else if (g_date_compare (&sdate, &next_cutoff) < 0)
        {
            if (is_bill_payment)
                closed_payments += u;
            else
                open_charges += (-u);
        }
        else
        {
            if (!is_bill_payment)
                future_charges += (-u);
        }
    }

    int64_t owed_close = -before_closed_cutoff_signed;
    int64_t closed_remaining = std::max<int64_t>(0, owed_close - closed_payments);
    int64_t prepay_credit = std::max<int64_t>(0, closed_payments - std::max<int64_t>(0, owed_close))
                          + std::max<int64_t>(0, -owed_close);
    int64_t open_bal = std::max<int64_t>(0, open_charges - prepay_credit);

    out.owed_at_close = mk_num (owed_close);
    out.closed_cycle_charges = mk_num (closed_charges);
    out.payments_for_closed = mk_num (closed_payments);
    out.closed_bill_remaining = mk_num (closed_remaining);
    out.open_cycle_charges = mk_num (open_charges);
    out.open_bill_balance = mk_num (open_bal);
    out.future_booked_charges = mk_num (std::max<int64_t>(0, future_charges));
    return out;
}

void
gnc_cc_bill_payment_dialog_with_preset (GtkWindow *parent,
                                        Account *card_account,
                                        gnc_numeric preset_amount,
                                        time64 preset_date,
                                        const char *preset_desc)
{
    QofBook *book = gnc_get_current_book ();
    if (!book)
        return;

    if (qof_book_is_readonly (book))
    {
        gnc_error_dialog (parent, "%s",
                          _("The current book is read-only. Payment transfers cannot be created."));
        return;
    }

    if (!is_card_like (card_account))
        card_account = find_default_card_account (book);

    if (!card_account)
    {
        gnc_error_dialog (parent, "%s",
                          _("No Credit Card account was found in the current book."));
        return;
    }

    time64 now = gnc_time (nullptr);
    GDate today = time64_to_gdate (now);
    auto summary = gnc_compute_cc_cycle_summary (card_account, today);

    Account *from_account = find_default_payment_source (book, card_account);

    gnc_numeric pay_amount = preset_amount;
    if (gnc_numeric_check (pay_amount) != GNC_ERROR_OK || !gnc_numeric_positive_p (pay_amount))
    {
        if (gnc_numeric_positive_p (summary.closed_bill_remaining))
            pay_amount = summary.closed_bill_remaining;
        else if (gnc_numeric_positive_p (summary.open_bill_balance))
            pay_amount = summary.open_bill_balance;
        else
            pay_amount = gnc_numeric_zero ();
    }

    time64 pay_date = preset_date;
    if (pay_date <= 0)
    {
        if (g_date_valid (&summary.closed_due_date))
            pay_date = gdate_to_time64 (summary.closed_due_date);
        else
            pay_date = now;
    }

    const char *card_name = xaccAccountGetName (card_account);
    std::string desc = (preset_desc && *preset_desc)
        ? std::string (preset_desc)
        : (std::string (_("Credit Card Bill Payment")) + " — " + (card_name ? card_name : "") +
           (summary.cycle_configured
                ? (" (" + format_gdate_ym (g_date_valid (&summary.closed_due_date)
                                                ? summary.closed_due_date
                                                : summary.closed_cutoff) + ")")
                : ""));

    gnc_commodity *curr = xaccAccountGetCommodity (card_account);
    GNCPrintAmountInfo pinfo = curr ? gnc_commodity_print_info (curr, TRUE)
                                    : gnc_default_print_info (TRUE);

    std::ostringstream info;
    info << _("Card") << ": " << (card_name ? card_name : "");
    if (summary.cycle_configured)
    {
        info << "  |  " << _("Closed") << ": " << format_gdate_iso (summary.closed_start)
             << " → " << format_gdate_iso (summary.closed_end);
        if (g_date_valid (&summary.closed_due_date))
            info << "  (" << _("Due") << ": " << format_gdate_iso (summary.closed_due_date) << ")";
        info << "\n" << _("Closed Remaining") << ": "
             << xaccPrintAmount (summary.closed_bill_remaining, pinfo)
             << "  |  " << _("Open Statement") << ": "
             << xaccPrintAmount (summary.open_bill_balance, pinfo);
    }
    else
    {
        info << "  |  " << _("Open Balance") << ": "
             << xaccPrintAmount (summary.open_bill_balance, pinfo)
             << "  (" << _("Closing/Due days not configured") << ")";
    }

    XferDialog *xfer = gnc_xfer_dialog (GTK_WIDGET (parent), from_account);
    gnc_xfer_dialog_set_title (xfer, _("Pay Credit Card Bill"));
    gnc_xfer_dialog_set_information_label (xfer, info.str ().c_str ());
    if (from_account)
        gnc_xfer_dialog_select_from_account (xfer, from_account);
    gnc_xfer_dialog_select_to_account (xfer, card_account);
    if (gnc_numeric_positive_p (pay_amount))
        gnc_xfer_dialog_set_amount (xfer, pay_amount);
    gnc_xfer_dialog_set_date (xfer, pay_date);
    gnc_xfer_dialog_set_description (xfer, desc.c_str ());

    auto *ctx = new CCPaymentCbCtx;
    ctx->card_guid = *xaccAccountGetGUID (card_account);
    gnc_xfer_dialog_set_txn_cb (xfer, on_cc_payment_txn_created, ctx);
}

void
gnc_cc_bill_payment_dialog (GtkWindow *parent, Account *card_account)
{
    gnc_cc_bill_payment_dialog_with_preset (parent, card_account, gnc_numeric_zero (), 0, nullptr);
}

void
gnc_cc_cycle_config_dialog (GtkWindow *parent, Account *card_account)
{
    QofBook *book = gnc_get_current_book ();
    if (!is_card_like (card_account))
        card_account = find_default_card_account (book);

    if (!card_account)
    {
        gnc_error_dialog (parent, "%s",
                          _("No Credit Card account was found in the current book."));
        return;
    }

    if (qof_book_is_readonly (book))
    {
        gnc_error_dialog (parent, "%s",
                          _("The current book is read-only. Account properties cannot be edited."));
        return;
    }

    CycleDialogState st;
    st.card = card_account;
    const char *cname = xaccAccountGetName (card_account);
    std::string title = std::string (_("Credit Card Billing Cycle")) +
                        (cname ? (std::string (" — ") + cname) : "");

    st.dialog = gtk_dialog_new_with_buttons (
        title.c_str (),
        parent,
        static_cast<GtkDialogFlags>(GTK_DIALOG_MODAL | GTK_DIALOG_DESTROY_WITH_PARENT),
        _("_Cancel"), GTK_RESPONSE_CANCEL,
        _("_Save Cycle"), GTK_RESPONSE_OK,
        nullptr);
    gtk_window_set_default_size (GTK_WINDOW (st.dialog), 460, -1);

    GtkWidget *content = gtk_dialog_get_content_area (GTK_DIALOG (st.dialog));
    GtkWidget *vbox = gtk_box_new (GTK_ORIENTATION_VERTICAL, 10);
    gtk_container_set_border_width (GTK_CONTAINER (vbox), 12);
    gtk_box_pack_start (GTK_BOX (content), vbox, TRUE, TRUE, 0);

    GtkWidget *grid = gtk_grid_new ();
    gtk_grid_set_row_spacing (GTK_GRID (grid), 8);
    gtk_grid_set_column_spacing (GTK_GRID (grid), 12);
    gtk_box_pack_start (GTK_BOX (vbox), grid, FALSE, FALSE, 0);

    st.closing_spin = gtk_spin_button_new_with_range (0, 31, 1);
    st.due_spin = gtk_spin_button_new_with_range (0, 31, 1);
    gtk_spin_button_set_value (GTK_SPIN_BUTTON (st.closing_spin),
                               xaccAccountGetCreditClosingDay (card_account));
    gtk_spin_button_set_value (GTK_SPIN_BUTTON (st.due_spin),
                               xaccAccountGetCreditDueDay (card_account));

    GtkWidget *c_lbl = gtk_label_new_with_mnemonic (_("_Closing Day (1–31, 0 = unset):"));
    gtk_widget_set_halign (c_lbl, GTK_ALIGN_END);
    gtk_label_set_mnemonic_widget (GTK_LABEL (c_lbl), st.closing_spin);
    gtk_grid_attach (GTK_GRID (grid), c_lbl, 0, 0, 1, 1);
    gtk_grid_attach (GTK_GRID (grid), st.closing_spin, 1, 0, 1, 1);

    GtkWidget *d_lbl = gtk_label_new_with_mnemonic (_("_Due Day (1–31, 0 = unset):"));
    gtk_widget_set_halign (d_lbl, GTK_ALIGN_END);
    gtk_label_set_mnemonic_widget (GTK_LABEL (d_lbl), st.due_spin);
    gtk_grid_attach (GTK_GRID (grid), d_lbl, 0, 1, 1, 1);
    gtk_grid_attach (GTK_GRID (grid), st.due_spin, 1, 1, 1, 1);

    st.preview_label = gtk_label_new ("");
    gtk_widget_set_halign (st.preview_label, GTK_ALIGN_START);
    gtk_label_set_line_wrap (GTK_LABEL (st.preview_label), TRUE);
    gtk_box_pack_start (GTK_BOX (vbox), st.preview_label, FALSE, FALSE, 4);

    g_signal_connect (st.closing_spin, "value-changed", G_CALLBACK (on_cycle_spin_changed), &st);
    g_signal_connect (st.due_spin, "value-changed", G_CALLBACK (on_cycle_spin_changed), &st);

    update_cycle_dialog_preview (&st);
    gtk_widget_show_all (st.dialog);

    if (gtk_dialog_run (GTK_DIALOG (st.dialog)) == GTK_RESPONSE_OK)
    {
        gint cday = gtk_spin_button_get_value_as_int (GTK_SPIN_BUTTON (st.closing_spin));
        gint dday = gtk_spin_button_get_value_as_int (GTK_SPIN_BUTTON (st.due_spin));
        xaccAccountSetCreditClosingDay (card_account, cday);
        xaccAccountSetCreditDueDay (card_account, dday);
    }

    gtk_widget_destroy (st.dialog);
}

void
gnc_cc_urls_initialize (void)
{
    gnc_html_register_urltype (URL_TYPE_CC_PAY, "gnc-cc-pay");
    gnc_html_register_urltype (URL_TYPE_CC_CYCLE, "gnc-cc-cycle");
    gnc_html_register_url_handler (URL_TYPE_CC_PAY, cc_pay_url_cb);
    gnc_html_register_url_handler (URL_TYPE_CC_CYCLE, cc_cycle_url_cb);
}
