/********************************************************************\
 * dialog-installment-purchase.cpp -- Create credit card installment*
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

#include <config.h>

#include <gtk/gtk.h>
#include <glib/gi18n.h>

#include <algorithm>
#include <cstdint>
#include <cstdio>
#include <iomanip>
#include <sstream>
#include <string>
#include <vector>

#include "Account.h"
#include "Split.h"
#include "Transaction.h"
#include "dialog-installment-purchase.h"
#include "gnc-account-sel.h"
#include "gnc-amount-edit.h"
#include "gnc-commodity.h"
#include "gnc-component-manager.h"
#include "gnc-date-edit.h"
#include "gnc-engine.h"
#include "gnc-gui-query.h"
#include "gnc-numeric.hpp"
#include "gnc-session.h"
#include "gnc-ui-util.h"
#include "gnc-ui.h"

namespace
{

enum PreviewCols
{
    COL_NUM = 0,
    COL_DATE,
    COL_DESC,
    COL_AMOUNT,
    NUM_PREVIEW_COLS
};

std::string
trim_ws (const std::string &s)
{
    auto first = s.find_first_not_of (" \t\r\n");
    if (first == std::string::npos)
        return {};
    auto last = s.find_last_not_of (" \t\r\n");
    return s.substr (first, last - first + 1);
}

std::string
format_gdate_iso (const GDate &d)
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
format_installment_desc (const std::string &base_desc, int index, int total_count)
{
    char tag[32];
    if (total_count <= 99)
        std::snprintf (tag, sizeof (tag), " (%02d/%02d)", index, total_count);
    else
        std::snprintf (tag, sizeof (tag), " (%d/%d)", index, total_count);
    return base_desc + tag;
}

bool
is_card_like_account (const Account *acc)
{
    if (!acc)
        return false;
    auto t = xaccAccountGetType (acc);
    return t == ACCT_TYPE_CREDIT || t == ACCT_TYPE_LIABILITY;
}

bool
is_expense_like_account (const Account *acc)
{
    if (!acc)
        return false;
    auto t = xaccAccountGetType (acc);
    return t == ACCT_TYPE_EXPENSE || t == ACCT_TYPE_ASSET || t == ACCT_TYPE_LIABILITY;
}

Account*
find_first_credit_account (QofBook *book)
{
    if (!book)
        return nullptr;
    Account *root = gnc_book_get_root_account (book);
    if (!root)
        return nullptr;
    GList *desc = gnc_account_get_descendants_sorted (root);
    Account *found = nullptr;
    for (GList *n = desc; n; n = n->next)
    {
        auto *acc = static_cast<Account*>(n->data);
        if (acc && xaccAccountGetType (acc) == ACCT_TYPE_CREDIT &&
            !xaccAccountGetPlaceholder (acc) && !xaccAccountGetHidden (acc))
        {
            found = acc;
            break;
        }
    }
    if (!found)
    {
        for (GList *n = desc; n; n = n->next)
        {
            auto *acc = static_cast<Account*>(n->data);
            if (acc && xaccAccountGetType (acc) == ACCT_TYPE_CREDIT)
            {
                found = acc;
                break;
            }
        }
    }
    g_list_free (desc);
    return found;
}

} // namespace

GDate
gnc_installment_add_months_clamped (GDate base_date, int months_delta)
{
    GDate result;
    g_date_clear (&result, 1);
    if (!g_date_valid (&base_date))
        return result;

    int year = static_cast<int>(g_date_get_year (&base_date));
    int month0 = static_cast<int>(g_date_get_month (&base_date)) - 1;
    int day = static_cast<int>(g_date_get_day (&base_date));

    int total_months = year * 12 + month0 + months_delta;
    if (total_months < 0)
        return result;

    int target_year = total_months / 12;
    int target_month0 = total_months % 12;
    if (target_month0 < 0)
    {
        target_month0 += 12;
        --target_year;
    }
    if (target_year < 1)
        return result;

    auto gmonth = static_cast<GDateMonth>(target_month0 + 1);
    auto gyear = static_cast<GDateYear>(target_year);
    guint8 max_day = g_date_get_days_in_month (gmonth, gyear);
    guint8 clamped_day = static_cast<guint8>(std::min<int>(day, max_day));

    g_date_set_dmy (&result, clamped_day, gmonth, gyear);
    return result;
}

std::vector<GncInstallmentItem>
gnc_compute_installment_schedule (const GncInstallmentSpec &spec,
                                  int scu,
                                  std::string *err_out)
{
    auto fail = [&](const std::string &msg) -> std::vector<GncInstallmentItem> {
        if (err_out)
            *err_out = msg;
        return {};
    };

    std::string clean_desc = trim_ws (spec.description);
    if (clean_desc.empty ())
        return fail (_("Enter a description for the installment purchase."));

    if (spec.num_installments < 2 || spec.num_installments > 60)
        return fail (_("Number of installments must be between 2 and 60."));

    if (!g_date_valid (&spec.purchase_date))
        return fail (_("Enter a valid purchase date."));

    if (scu <= 0)
        return fail (_("Invalid account currency fraction."));

    if (gnc_numeric_check (spec.amount) != GNC_ERROR_OK ||
        !gnc_numeric_positive_p (spec.amount))
        return fail (_("Amount must be greater than zero."));

    gnc_numeric converted = gnc_numeric_convert (spec.amount, scu,
                                                 GNC_HOW_RND_ROUND_HALF_UP);
    if (gnc_numeric_check (converted) != GNC_ERROR_OK || converted.num <= 0)
        return fail (_("Amount must be at least one currency unit."));

    if (spec.timing_mode == GncInstallmentTimingMode::BY_CLOSING_DAY &&
        (spec.closing_day < 1 || spec.closing_day > 31))
        return fail (_("Closing day must be between 1 and 31."));

    int start_offset = 0;
    switch (spec.timing_mode)
    {
        case GncInstallmentTimingMode::SAME_MONTH:
            start_offset = 0;
            break;
        case GncInstallmentTimingMode::NEXT_MONTH:
            start_offset = 1;
            break;
        case GncInstallmentTimingMode::BY_CLOSING_DAY:
            start_offset = (static_cast<int>(g_date_get_day (&spec.purchase_date)) >= spec.closing_day) ? 1 : 0;
            break;
    }

    int64_t total_units = 0;
    int64_t base_units = 0;
    int64_t rem_units = 0;

    if (spec.amount_is_total)
    {
        total_units = converted.num;
        base_units = total_units / spec.num_installments;
        rem_units = total_units % spec.num_installments;
        if (base_units <= 0 && rem_units <= 0)
            return fail (_("Installment amount cannot be zero."));
    }
    else
    {
        base_units = converted.num;
        rem_units = 0;
    }

    std::vector<GncInstallmentItem> items;
    items.reserve (static_cast<size_t>(spec.num_installments));

    const int rem_target_idx = spec.remainder_on_first ? 1 : spec.num_installments;
    for (int i = 1; i <= spec.num_installments; ++i)
    {
        GDate d = gnc_installment_add_months_clamped (spec.purchase_date,
                                                      start_offset + (i - 1));
        if (!g_date_valid (&d))
            return fail (_("Computed installment date is out of valid range."));

        int64_t units = base_units + ((i == rem_target_idx) ? rem_units : 0);
        GncInstallmentItem item;
        item.index = i;
        item.total_count = spec.num_installments;
        item.post_date = d;
        item.description = format_installment_desc (clean_desc, i, spec.num_installments);
        item.amount = gnc_numeric_create (units, scu);
        items.push_back (std::move (item));
    }

    if (err_out)
        err_out->clear ();
    return items;
}

std::vector<Transaction*>
gnc_create_installment_transactions (QofBook *book,
                                     const GncInstallmentSpec &spec,
                                     std::string *err_out)
{
    auto fail = [&](const std::string &msg) -> std::vector<Transaction*> {
        if (err_out)
            *err_out = msg;
        return {};
    };

    if (!book)
        return fail (_("No active book."));
    if (qof_book_is_readonly (book))
        return fail (_("This book is read-only."));
    if (!spec.card_account)
        return fail (_("Select a credit card account."));
    if (!spec.expense_account)
        return fail (_("Select an expense account."));
    if (spec.card_account == spec.expense_account)
        return fail (_("Credit card and expense accounts must be different."));

    gnc_commodity *card_curr = xaccAccountGetCommodity (spec.card_account);
    gnc_commodity *exp_curr = xaccAccountGetCommodity (spec.expense_account);
    if (!card_curr || !exp_curr)
        return fail (_("Both accounts must have valid currencies."));
    if (!gnc_commodity_equiv (card_curr, exp_curr))
        return fail (_("Credit card and expense accounts must use the same currency."));

    int scu = std::max (1, gnc_commodity_get_fraction (card_curr));
    auto schedule = gnc_compute_installment_schedule (spec, scu, err_out);
    if (schedule.empty ())
        return {};

    std::string user_notes = trim_ws (spec.notes);
    std::string purchase_iso = format_gdate_iso (spec.purchase_date);

    gnc_suspend_gui_refresh ();
    std::vector<Transaction*> created;
    created.reserve (schedule.size ());

    for (const auto &item : schedule)
    {
        Transaction *txn = xaccMallocTransaction (book);
        xaccTransBeginEdit (txn);
        xaccTransSetCurrency (txn, card_curr);
        xaccTransSetDatePostedGDate (txn, item.post_date);
        xaccTransSetDescription (txn, item.description.c_str ());

        bool shifted = (g_date_compare (&item.post_date, &spec.purchase_date) != 0);
        if (!user_notes.empty () || shifted)
        {
            std::string note = user_notes;
            if (shifted && !purchase_iso.empty ())
            {
                if (!note.empty ())
                    note += " | ";
                note += std::string (_("Purchase date: ")) + purchase_iso;
            }
            if (!note.empty ())
                xaccTransSetNotes (txn, note.c_str ());
        }

        // Credit card is a liability: a charge decreases balance (negative split)
        Split *card_split = xaccMallocSplit (book);
        xaccSplitSetParent (card_split, txn);
        xaccSplitSetAccount (card_split, spec.card_account);
        gnc_numeric neg_amt = gnc_numeric_neg (item.amount);
        xaccSplitSetValue (card_split, neg_amt);
        xaccSplitSetAmount (card_split, neg_amt);

        // Expense increases positively
        Split *exp_split = xaccMallocSplit (book);
        xaccSplitSetParent (exp_split, txn);
        xaccSplitSetAccount (exp_split, spec.expense_account);
        xaccSplitSetValue (exp_split, item.amount);
        xaccSplitSetAmount (exp_split, item.amount);

        xaccTransCommitEdit (txn);
        created.push_back (txn);
    }

    gnc_resume_gui_refresh ();
    if (err_out)
        err_out->clear ();
    return created;
}

namespace
{

struct InstallmentDialogState
{
    GtkWidget *dialog = nullptr;
    GtkWidget *card_sel = nullptr;
    GtkWidget *exp_sel = nullptr;
    GtkWidget *desc_entry = nullptr;
    GtkWidget *notes_entry = nullptr;
    GtkWidget *total_radio = nullptr;
    GtkWidget *per_inst_radio = nullptr;
    GtkWidget *amount_edit = nullptr;
    GtkWidget *num_spin = nullptr;
    GtkWidget *date_edit = nullptr;
    GtkWidget *timing_combo = nullptr;
    GtkWidget *closing_day_spin = nullptr;
    GtkWidget *closing_day_label = nullptr;
    GtkWidget *rem_first_check = nullptr;
    GtkWidget *summary_label = nullptr;
    GtkWidget *create_btn = nullptr;
    GtkListStore *preview_store = nullptr;
};

GncInstallmentSpec
read_dialog_spec (InstallmentDialogState *st)
{
    GncInstallmentSpec spec;
    spec.card_account = gnc_account_sel_get_account (GNC_ACCOUNT_SEL (st->card_sel));
    spec.expense_account = gnc_account_sel_get_account (GNC_ACCOUNT_SEL (st->exp_sel));
    const char *raw_desc = gtk_entry_get_text (GTK_ENTRY (st->desc_entry));
    spec.description = raw_desc ? raw_desc : "";
    const char *raw_notes = gtk_entry_get_text (GTK_ENTRY (st->notes_entry));
    spec.notes = raw_notes ? raw_notes : "";
    spec.amount_is_total = gtk_toggle_button_get_active (GTK_TOGGLE_BUTTON (st->total_radio)) != FALSE;
    spec.num_installments = gtk_spin_button_get_value_as_int (GTK_SPIN_BUTTON (st->num_spin));
    gnc_date_edit_get_gdate (GNC_DATE_EDIT (st->date_edit), &spec.purchase_date);

    int mode_idx = gtk_combo_box_get_active (GTK_COMBO_BOX (st->timing_combo));
    if (mode_idx == 1)
        spec.timing_mode = GncInstallmentTimingMode::NEXT_MONTH;
    else if (mode_idx == 2)
        spec.timing_mode = GncInstallmentTimingMode::BY_CLOSING_DAY;
    else
        spec.timing_mode = GncInstallmentTimingMode::SAME_MONTH;

    spec.closing_day = gtk_spin_button_get_value_as_int (GTK_SPIN_BUTTON (st->closing_day_spin));
    spec.remainder_on_first = gtk_toggle_button_get_active (GTK_TOGGLE_BUTTON (st->rem_first_check)) != FALSE;

    gnc_numeric parsed_amt = gnc_numeric_zero ();
    gint valid_res = gnc_amount_edit_expr_is_valid (GNC_AMOUNT_EDIT (st->amount_edit),
                                                    &parsed_amt, TRUE, nullptr);
    if (valid_res == 0)
        spec.amount = parsed_amt;
    else
        spec.amount = gnc_numeric_zero ();

    return spec;
}

void
refresh_preview (InstallmentDialogState *st)
{
    if (!st || !st->preview_store)
        return;

    gtk_list_store_clear (st->preview_store);

    GncInstallmentSpec spec = read_dialog_spec (st);
    const bool by_closing = (spec.timing_mode == GncInstallmentTimingMode::BY_CLOSING_DAY);
    gtk_widget_set_sensitive (st->closing_day_spin, by_closing);
    gtk_widget_set_sensitive (st->closing_day_label, by_closing);
    gtk_widget_set_sensitive (st->rem_first_check, spec.amount_is_total);

    std::string err;
    gnc_commodity *curr = nullptr;
    if (!spec.card_account)
        err = _("Select a credit card account.");
    else if (!spec.expense_account)
        err = _("Select an expense account.");
    else if (spec.card_account == spec.expense_account)
        err = _("Credit card and expense accounts must be different.");
    else
    {
        gnc_commodity *c1 = xaccAccountGetCommodity (spec.card_account);
        gnc_commodity *c2 = xaccAccountGetCommodity (spec.expense_account);
        if (!c1 || !c2 || !gnc_commodity_equiv (c1, c2))
            err = _("Credit card and expense accounts must share the same currency.");
        else
            curr = c1;
    }

    int scu = curr ? std::max (1, gnc_commodity_get_fraction (curr)) : 100;
    std::vector<GncInstallmentItem> items;
    if (err.empty ())
        items = gnc_compute_installment_schedule (spec, scu, &err);

    if (!err.empty () || items.empty ())
    {
        gtk_widget_set_sensitive (st->create_btn, FALSE);
        gchar *esc = g_markup_escape_text (err.c_str (), -1);
        gchar *markup = g_strdup_printf ("<span foreground='#b91c1c'>%s</span>", esc);
        gtk_label_set_markup (GTK_LABEL (st->summary_label), markup);
        g_free (markup);
        g_free (esc);
        return;
    }

    GNCPrintAmountInfo pinfo = curr ? gnc_commodity_print_info (curr, TRUE)
                                    : gnc_default_print_info (TRUE);

    int64_t total_units = 0;
    for (const auto &item : items)
    {
        total_units += item.amount.num;
        std::string idx_str = std::to_string (item.index) + "/" + std::to_string (item.total_count);
        std::string date_str = format_gdate_iso (item.post_date);
        const char *amt_str = xaccPrintAmount (item.amount, pinfo);

        GtkTreeIter iter;
        gtk_list_store_append (st->preview_store, &iter);
        gtk_list_store_set (st->preview_store, &iter,
                            COL_NUM, idx_str.c_str (),
                            COL_DATE, date_str.c_str (),
                            COL_DESC, item.description.c_str (),
                            COL_AMOUNT, amt_str ? amt_str : "",
                            -1);
    }

    gnc_numeric total_num = gnc_numeric_create (total_units, scu);
    std::string total_str = xaccPrintAmount (total_num, pinfo);
    std::string first_str = xaccPrintAmount (items.front ().amount, pinfo);
    std::string last_str = xaccPrintAmount (items.back ().amount, pinfo);
    std::string start_iso = format_gdate_iso (items.front ().post_date);
    std::string end_iso = format_gdate_iso (items.back ().post_date);

    std::ostringstream oss;
    oss << items.size () << "x " << ((first_str == last_str) ? first_str : (first_str + " … " + last_str))
        << "  |  " << _("Total") << ": " << total_str
        << "  |  " << start_iso << " → " << end_iso;

    gchar *esc = g_markup_escape_text (oss.str ().c_str (), -1);
    gchar *markup = g_strdup_printf ("<span foreground='#1b7a2e'><b>%s</b></span>", esc);
    gtk_label_set_markup (GTK_LABEL (st->summary_label), markup);
    g_free (markup);
    g_free (esc);

    gtk_widget_set_sensitive (st->create_btn, TRUE);
}

void refresh_preview (InstallmentDialogState *st);

void
sync_card_closing_day (InstallmentDialogState *st)
{
    if (!st || !st->card_sel || !st->closing_day_spin || !st->timing_combo)
        return;
    Account *card = gnc_account_sel_get_account (GNC_ACCOUNT_SEL (st->card_sel));
    if (!card)
        return;
    gint cday = xaccAccountGetCreditClosingDay (card);
    if (cday >= 1 && cday <= 31)
    {
        gtk_spin_button_set_value (GTK_SPIN_BUTTON (st->closing_day_spin), cday);
        gtk_combo_box_set_active (GTK_COMBO_BOX (st->timing_combo), 2);
    }
}

void
on_input_changed (GtkWidget*, gpointer data)
{
    refresh_preview (static_cast<InstallmentDialogState*>(data));
}

void
on_card_sel_changed (GtkWidget*, gpointer data)
{
    auto *st = static_cast<InstallmentDialogState*>(data);
    sync_card_closing_day (st);
    refresh_preview (st);
}

void
on_dialog_response (GtkDialog *dialog, gint response_id, gpointer data)
{
    auto *st = static_cast<InstallmentDialogState*>(data);
    if (response_id == GTK_RESPONSE_OK)
    {
        QofBook *book = gnc_get_current_book ();
        GncInstallmentSpec spec = read_dialog_spec (st);
        std::string err;
        auto created = gnc_create_installment_transactions (book, spec, &err);
        if (created.empty ())
        {
            gnc_error_dialog (GTK_WINDOW (dialog), "%s",
                              err.empty () ? _("Could not create installment transactions.") : err.c_str ());
            return;
        }
    }
    gtk_widget_destroy (GTK_WIDGET (dialog));
}

void
on_dialog_destroy (GtkWidget*, gpointer data)
{
    delete static_cast<InstallmentDialogState*>(data);
}

} // namespace

void
gnc_installment_purchase_dialog (GtkWindow *parent, Account *initial_account)
{
    QofBook *book = gnc_get_current_book ();
    if (!book)
        return;

    if (qof_book_is_readonly (book))
    {
        gnc_error_dialog (parent, "%s",
                          _("The current book is read-only. Installment transactions cannot be created."));
        return;
    }

    auto *st = new InstallmentDialogState;
    st->dialog = gtk_dialog_new_with_buttons (
        _("Credit Card Installment Purchase"),
        parent,
        static_cast<GtkDialogFlags>(GTK_DIALOG_MODAL | GTK_DIALOG_DESTROY_WITH_PARENT),
        _("_Cancel"), GTK_RESPONSE_CANCEL,
        _("_Create Installments"), GTK_RESPONSE_OK,
        nullptr);
    gtk_window_set_default_size (GTK_WINDOW (st->dialog), 640, 560);
    st->create_btn = gtk_dialog_get_widget_for_response (GTK_DIALOG (st->dialog), GTK_RESPONSE_OK);

    GtkWidget *content = gtk_dialog_get_content_area (GTK_DIALOG (st->dialog));
    auto *vbox = gtk_box_new (GTK_ORIENTATION_VERTICAL, 8);
    gtk_container_set_border_width (GTK_CONTAINER (vbox), 12);
    gtk_box_pack_start (GTK_BOX (content), vbox, TRUE, TRUE, 0);

    auto *grid = gtk_grid_new ();
    gtk_grid_set_row_spacing (GTK_GRID (grid), 6);
    gtk_grid_set_column_spacing (GTK_GRID (grid), 10);
    gtk_box_pack_start (GTK_BOX (vbox), grid, FALSE, FALSE, 0);

    int row = 0;
    auto add_row = [&](const char *label_text, GtkWidget *widget) {
        GtkWidget *lbl = gtk_label_new_with_mnemonic (label_text);
        gtk_widget_set_halign (lbl, GTK_ALIGN_START);
        gtk_label_set_mnemonic_widget (GTK_LABEL (lbl), widget);
        gtk_grid_attach (GTK_GRID (grid), lbl, 0, row, 1, 1);
        gtk_widget_set_hexpand (widget, TRUE);
        gtk_grid_attach (GTK_GRID (grid), widget, 1, row, 1, 1);
        ++row;
    };

    // Credit Card Account selector
    st->card_sel = gnc_account_sel_new ();
    GList *card_types = nullptr;
    card_types = g_list_append (card_types, GINT_TO_POINTER (ACCT_TYPE_CREDIT));
    card_types = g_list_append (card_types, GINT_TO_POINTER (ACCT_TYPE_LIABILITY));
    gnc_account_sel_set_acct_filters (GNC_ACCOUNT_SEL (st->card_sel), card_types, nullptr);
    g_list_free (card_types);
    Account *default_card = is_card_like_account (initial_account)
                                ? initial_account
                                : find_first_credit_account (book);
    if (default_card)
        gnc_account_sel_set_account (GNC_ACCOUNT_SEL (st->card_sel), default_card, FALSE);
    else
        gnc_account_sel_set_account (GNC_ACCOUNT_SEL (st->card_sel), nullptr, TRUE);
    add_row (_("Credit _Card Account:"), st->card_sel);

    // Expense Account selector
    st->exp_sel = gnc_account_sel_new ();
    GList *exp_types = nullptr;
    exp_types = g_list_append (exp_types, GINT_TO_POINTER (ACCT_TYPE_EXPENSE));
    exp_types = g_list_append (exp_types, GINT_TO_POINTER (ACCT_TYPE_ASSET));
    exp_types = g_list_append (exp_types, GINT_TO_POINTER (ACCT_TYPE_LIABILITY));
    gnc_account_sel_set_acct_filters (GNC_ACCOUNT_SEL (st->exp_sel), exp_types, nullptr);
    g_list_free (exp_types);
    gnc_account_sel_set_new_account_ability (GNC_ACCOUNT_SEL (st->exp_sel), TRUE);
    if (is_expense_like_account (initial_account) && initial_account != default_card)
        gnc_account_sel_set_account (GNC_ACCOUNT_SEL (st->exp_sel), initial_account, FALSE);
    else
        gnc_account_sel_set_account (GNC_ACCOUNT_SEL (st->exp_sel), nullptr, TRUE);
    add_row (_("_Expense Account:"), st->exp_sel);

    // Description & Notes
    st->desc_entry = gtk_entry_new ();
    gtk_entry_set_placeholder_text (GTK_ENTRY (st->desc_entry), _("e.g. Notebook, Airline Ticket"));
    add_row (_("_Description:"), st->desc_entry);

    st->notes_entry = gtk_entry_new ();
    gtk_entry_set_placeholder_text (GTK_ENTRY (st->notes_entry), _("Optional notes"));
    add_row (_("_Notes:"), st->notes_entry);

    // Amount mode radios
    st->total_radio = gtk_radio_button_new_with_label (nullptr, _("Total Purchase Amount"));
    st->per_inst_radio = gtk_radio_button_new_with_label_from_widget (
        GTK_RADIO_BUTTON (st->total_radio), _("Per-Installment Amount"));
    gtk_toggle_button_set_active (GTK_TOGGLE_BUTTON (st->total_radio), TRUE);
    GtkWidget *mode_box = gtk_box_new (GTK_ORIENTATION_HORIZONTAL, 12);
    gtk_box_pack_start (GTK_BOX (mode_box), st->total_radio, FALSE, FALSE, 0);
    gtk_box_pack_start (GTK_BOX (mode_box), st->per_inst_radio, FALSE, FALSE, 0);
    add_row (_("Amount _Input:"), mode_box);

    // Amount + Installments row
    st->amount_edit = gnc_amount_edit_new ();
    gtk_widget_set_hexpand (st->amount_edit, TRUE);
    st->num_spin = gtk_spin_button_new_with_range (2, 60, 1);
    gtk_spin_button_set_value (GTK_SPIN_BUTTON (st->num_spin), 2);
    GtkWidget *amt_row = gtk_box_new (GTK_ORIENTATION_HORIZONTAL, 8);
    gtk_box_pack_start (GTK_BOX (amt_row), st->amount_edit, TRUE, TRUE, 0);
    gtk_box_pack_start (GTK_BOX (amt_row), gtk_label_new (_("Installments:")), FALSE, FALSE, 0);
    gtk_box_pack_start (GTK_BOX (amt_row), st->num_spin, FALSE, FALSE, 0);
    add_row (_("_Amount:"), amt_row);

    // Purchase Date
    st->date_edit = gnc_date_edit_new (gnc_time (nullptr), FALSE, FALSE);
    add_row (_("Purchase _Date:"), st->date_edit);

    // First Installment Timing + Closing Day
    st->timing_combo = gtk_combo_box_text_new ();
    gtk_combo_box_text_append_text (GTK_COMBO_BOX_TEXT (st->timing_combo),
                                    _("Same month as purchase date"));
    gtk_combo_box_text_append_text (GTK_COMBO_BOX_TEXT (st->timing_combo),
                                    _("Next month (+1 month)"));
    gtk_combo_box_text_append_text (GTK_COMBO_BOX_TEXT (st->timing_combo),
                                    _("Auto from statement closing day"));
    gtk_combo_box_set_active (GTK_COMBO_BOX (st->timing_combo), 0);

    st->closing_day_label = gtk_label_new (_("Closing Day:"));
    st->closing_day_spin = gtk_spin_button_new_with_range (1, 31, 1);
    gtk_spin_button_set_value (GTK_SPIN_BUTTON (st->closing_day_spin), 10);

    GtkWidget *timing_box = gtk_box_new (GTK_ORIENTATION_HORIZONTAL, 8);
    gtk_box_pack_start (GTK_BOX (timing_box), st->timing_combo, TRUE, TRUE, 0);
    gtk_box_pack_start (GTK_BOX (timing_box), st->closing_day_label, FALSE, FALSE, 0);
    gtk_box_pack_start (GTK_BOX (timing_box), st->closing_day_spin, FALSE, FALSE, 0);
    add_row (_("_First Installment:"), timing_box);

    // Remainder option
    st->rem_first_check = gtk_check_button_new_with_label (
        _("Put rounding remainder (cents) on 1st installment"));
    gtk_toggle_button_set_active (GTK_TOGGLE_BUTTON (st->rem_first_check), TRUE);
    gtk_grid_attach (GTK_GRID (grid), st->rem_first_check, 1, row, 1, 1);
    ++row;

    // Preview table
    GtkWidget *preview_frame = gtk_frame_new (_("Installments Preview"));
    gtk_box_pack_start (GTK_BOX (vbox), preview_frame, TRUE, TRUE, 0);

    st->preview_store = gtk_list_store_new (NUM_PREVIEW_COLS,
                                            G_TYPE_STRING,
                                            G_TYPE_STRING,
                                            G_TYPE_STRING,
                                            G_TYPE_STRING);
    GtkWidget *tv = gtk_tree_view_new_with_model (GTK_TREE_MODEL (st->preview_store));
    g_object_unref (st->preview_store);

    auto add_col = [&](const char *title, int col_id, gfloat xalign, bool expand) {
        GtkCellRenderer *r = gtk_cell_renderer_text_new ();
        g_object_set (r, "xalign", xalign, nullptr);
        GtkTreeViewColumn *col = gtk_tree_view_column_new_with_attributes (
            title, r, "text", col_id, nullptr);
        gtk_tree_view_column_set_expand (col, expand ? TRUE : FALSE);
        gtk_tree_view_column_set_alignment (col, xalign);
        gtk_tree_view_append_column (GTK_TREE_VIEW (tv), col);
    };
    add_col (_("#"), COL_NUM, 0.5f, false);
    add_col (_("Date"), COL_DATE, 0.0f, false);
    add_col (_("Description"), COL_DESC, 0.0f, true);
    add_col (_("Amount"), COL_AMOUNT, 1.0f, false);

    GtkWidget *sw = gtk_scrolled_window_new (nullptr, nullptr);
    gtk_scrolled_window_set_policy (GTK_SCROLLED_WINDOW (sw),
                                    GTK_POLICY_AUTOMATIC, GTK_POLICY_AUTOMATIC);
    gtk_widget_set_size_request (sw, -1, 190);
    gtk_container_add (GTK_CONTAINER (sw), tv);
    gtk_container_add (GTK_CONTAINER (preview_frame), sw);

    st->summary_label = gtk_label_new ("");
    gtk_widget_set_halign (st->summary_label, GTK_ALIGN_START);
    gtk_label_set_line_wrap (GTK_LABEL (st->summary_label), TRUE);
    gtk_box_pack_start (GTK_BOX (vbox), st->summary_label, FALSE, FALSE, 0);

    // Connect live refresh signals
    g_signal_connect (st->card_sel, "account_sel_changed", G_CALLBACK (on_card_sel_changed), st);
    g_signal_connect (st->exp_sel, "account_sel_changed", G_CALLBACK (on_input_changed), st);
    g_signal_connect (st->desc_entry, "changed", G_CALLBACK (on_input_changed), st);
    g_signal_connect (st->total_radio, "toggled", G_CALLBACK (on_input_changed), st);
    g_signal_connect (gnc_amount_edit_gtk_entry (GNC_AMOUNT_EDIT (st->amount_edit)),
                      "changed", G_CALLBACK (on_input_changed), st);
    g_signal_connect (st->num_spin, "value-changed", G_CALLBACK (on_input_changed), st);
    g_signal_connect (st->date_edit, "date_changed", G_CALLBACK (on_input_changed), st);
    g_signal_connect (GNC_DATE_EDIT (st->date_edit)->date_entry, "changed",
                      G_CALLBACK (on_input_changed), st);
    g_signal_connect (st->timing_combo, "changed", G_CALLBACK (on_input_changed), st);
    g_signal_connect (st->closing_day_spin, "value-changed", G_CALLBACK (on_input_changed), st);
    g_signal_connect (st->rem_first_check, "toggled", G_CALLBACK (on_input_changed), st);

    g_signal_connect (st->dialog, "response", G_CALLBACK (on_dialog_response), st);
    g_signal_connect (st->dialog, "destroy", G_CALLBACK (on_dialog_destroy), st);

    sync_card_closing_day (st);
    refresh_preview (st);
    gtk_widget_show_all (st->dialog);
    gtk_widget_grab_focus (st->desc_entry);
}
