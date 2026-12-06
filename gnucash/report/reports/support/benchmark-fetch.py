#!/usr/bin/env python3
"""Incremental fetcher and local CSV cache for GnuCash benchmarks and ticker histories."""

import argparse
import bisect
import concurrent.futures
import csv
import datetime
import json
import math
import os
import re
import sys
import threading
import unicodedata
import urllib.error
import urllib.parse
import urllib.request

USER_AGENT = "Mozilla/5.0"
LOOKBACK_DAYS = 10
BCB_CHUNK_DAYS = 1800
LEADING_OVERLAP_DAYS = 7
TRAILING_OVERLAP_DAYS = 7
ADJCLOSE_DRIFT_TOL = 0.001
HORIZON_FALLBACK_YEARS = (10, 5, 3, 1)

SUBUNIT_CURRENCIES = {
    "GBp": ("GBP", 0.01),
    "ZAc": ("ZAR", 0.01),
    "ILA": ("ILS", 0.01),
}

TESOURO_CSV_URL = (
    "https://www.tesourotransparente.gov.br/ckan/dataset/"
    "df56aa42-484a-4a59-8184-7676580c81e3/resource/"
    "796d2059-14e9-44e3-80c9-2d9e30b405c1/download/"
    "precotaxatesourodireto.csv"
)


def _strip_accents_lower(text):
    decomposed = unicodedata.normalize("NFKD", text or "")
    ascii_text = "".join(ch for ch in decomposed if not unicodedata.combining(ch))
    return ascii_text.lower()


def parse_tesouro_spec(spec):
    """Parse 'TESOURO:<symbol>' or 'TESOURO:<symbol>|<fullname>'."""
    body = spec[len("TESOURO:"):].strip()
    if "|" in body:
        sym, full = body.split("|", 1)
        return sym.strip(), full.strip()
    return body, body


def spec_to_key(spec):
    if spec in ("CDI", "IPCA", "IBOVESPA", "SP500_BRL"):
        return spec
    if spec.startswith("YAHOO:"):
        ticker = spec[len("YAHOO:"):].strip()
        if not ticker:
            raise ValueError("Empty Yahoo Finance ticker")
        safe = re.sub(r"[^A-Za-z0-9._-]", "_", ticker)
        return f"YAHOO_{safe}"
    if spec.startswith("FX:"):
        parts = spec.split(":")
        if len(parts) != 3 or not parts[1].strip() or not parts[2].strip():
            raise ValueError(f"Invalid FX spec: {spec}")
        fc = re.sub(r"[^A-Z0-9._-]", "_", parts[1].strip().upper())
        tc = re.sub(r"[^A-Z0-9._-]", "_", parts[2].strip().upper())
        return f"FX_{fc}_{tc}"
    if spec.startswith("TESOURO:"):
        sym, _ = parse_tesouro_spec(spec)
        if not sym:
            raise ValueError("Empty Tesouro Direto spec")
        safe = re.sub(r"[^a-z0-9._-]+", "_", _strip_accents_lower(sym)).strip("_")
        return f"TESOURO_{safe or 'bond'}"
    raise ValueError(f"Unsupported benchmark spec: {spec}")


def load_cache_with_meta(cache_path):
    """Return (fetched_start, fetched_end, rows_dict, meta_dict) from cache CSV."""
    fetched_start = None
    fetched_end = None
    rows = {}
    meta = {}
    if not os.path.exists(cache_path):
        return fetched_start, fetched_end, rows, meta
    with open(cache_path, "r", encoding="utf-8", newline="") as fh:
        lines = fh.readlines()
    data_lines = []
    for line in lines:
        stripped = line.strip()
        if stripped.startswith("# fetched:"):
            m = re.match(
                r"^#\s*fetched:\s*(\d{4}-\d{2}-\d{2})\.\.(\d{4}-\d{2}-\d{2})$",
                stripped,
            )
            if m:
                fetched_start = datetime.date.fromisoformat(m.group(1))
                fetched_end = datetime.date.fromisoformat(m.group(2))
        elif stripped.startswith("# "):
            kv = stripped[2:].split(":", 1)
            if len(kv) == 2:
                k = kv[0].strip().lower()
                v = kv[1].strip()
                if k in ("currency", "source", "earliest_available") and v:
                    meta[k] = v
        elif stripped and not stripped.startswith("#"):
            data_lines.append(line)
    if data_lines:
        reader = csv.DictReader(data_lines)
        for row in reader:
            d = (row.get("date") or "").strip()
            v = (row.get("value") or "").strip()
            if d and v:
                try:
                    val = float(v)
                    if math.isfinite(val):
                        rows[d] = val
                except ValueError:
                    continue
    return fetched_start, fetched_end, rows, meta


def load_cache(cache_path):
    """Backward-compatible wrapper returning (fetched_start, fetched_end, rows_dict)."""
    fetched_start, fetched_end, rows, _ = load_cache_with_meta(cache_path)
    return fetched_start, fetched_end, rows


def save_cache(cache_path, fetched_start, fetched_end, rows, meta=None):
    os.makedirs(os.path.dirname(cache_path), exist_ok=True)
    tmp_path = f"{cache_path}.tmp.{os.getpid()}.{threading.get_ident()}"
    meta = dict(meta or {})
    if rows:
        meta["earliest_available"] = min(rows.keys())
    with open(tmp_path, "w", encoding="utf-8", newline="") as fh:
        if fetched_start is not None and fetched_end is not None:
            fh.write(f"# fetched: {fetched_start.isoformat()}..{fetched_end.isoformat()}\n")
        for key in ("currency", "source", "earliest_available"):
            val = (meta.get(key) or "").strip()
            if val:
                fh.write(f"# {key}: {val}\n")
        writer = csv.writer(fh)
        writer.writerow(["date", "value"])
        for d in sorted(rows.keys()):
            writer.writerow([d, f"{rows[d]:.8f}".rstrip("0").rstrip(".") or "0"])
    os.replace(tmp_path, cache_path)


def compute_missing_intervals(
    start_eff,
    end_eff,
    fetched_start,
    fetched_end,
    today=None,
    latest_row_date=None,
    trailing_overlap=TRAILING_OVERLAP_DAYS,
    leading_overlap=LEADING_OVERLAP_DAYS,
):
    if start_eff > end_eff:
        return []
    if fetched_start is None or fetched_end is None:
        return [(start_eff, end_eff)]
    intervals = []
    if start_eff < fetched_start:
        lead_end = min(end_eff, fetched_start + datetime.timedelta(days=leading_overlap))
        intervals.append((start_eff, lead_end))
    if end_eff > fetched_end:
        overlap_start = max(start_eff, fetched_end - datetime.timedelta(days=trailing_overlap))
        intervals.append((overlap_start, end_eff))
    elif (
        today is not None
        and end_eff == today
        and fetched_end >= today
        and (latest_row_date is None or latest_row_date < today)
    ):
        overlap_start = max(start_eff, today - datetime.timedelta(days=trailing_overlap))
        intervals.append((overlap_start, end_eff))
    return [(a, b) for (a, b) in intervals if a <= b]


def has_historical_rescaling(spec, old_rows, new_rows, prev_currency=None, new_currency=None):
    if spec in ("CDI", "IPCA") or spec.startswith("TESOURO:"):
        return False
    if prev_currency and new_currency and prev_currency.upper() != new_currency.upper():
        return True
    if not old_rows or not new_rows:
        return False
    for d_iso, new_val in new_rows.items():
        old_val = old_rows.get(d_iso)
        if old_val is not None and old_val > 0.0:
            if abs(new_val - old_val) / old_val > ADJCLOSE_DRIFT_TOL:
                return True
    return False


def http_get_json(url, headers=None, timeout=20):
    req_headers = {"User-Agent": USER_AGENT, "Accept": "application/json"}
    if headers:
        req_headers.update(headers)
    req = urllib.request.Request(url, headers=req_headers)
    with urllib.request.urlopen(req, timeout=timeout) as resp:
        return json.loads(resp.read().decode("utf-8"))


def fetch_cdi(start_d, end_d):
    """Fetch daily CDI % rates from BCB SGS series 12."""
    return _fetch_bcb_sgs(12, start_d, end_d, max_tol_days=7)


def fetch_ipca(start_d, end_d):
    """Fetch monthly IPCA % rates from BCB SGS series 433."""
    aligned_start = datetime.date(start_d.year, start_d.month, 1)
    return _fetch_bcb_sgs(433, aligned_start, end_d, max_tol_days=45)


def _fetch_bcb_sgs(series_id, start_d, end_d, max_tol_days=7):
    """Fetch BCB SGS JSON series into {YYYY-MM-DD: float}."""
    out = {}
    cur = start_d
    while cur <= end_d:
        chunk_end = min(end_d, cur + datetime.timedelta(days=BCB_CHUNK_DAYS))
        url = (
            f"https://api.bcb.gov.br/dados/serie/bcdata.sgs.{series_id}/dados"
            f"?formato=json&dataInicial={cur.strftime('%d/%m/%Y')}"
            f"&dataFinal={chunk_end.strftime('%d/%m/%Y')}"
        )
        try:
            payload = http_get_json(url)
        except urllib.error.HTTPError as exc:
            if exc.code == 404 and (chunk_end - cur).days <= max_tol_days:
                payload = []
            else:
                raise
        if isinstance(payload, dict) and ("error" in payload or "erro" in payload):
            if (chunk_end - cur).days <= max_tol_days:
                payload = []
            else:
                raise RuntimeError(payload.get("error") or payload.get("erro") or "BCB API error")
        if isinstance(payload, list):
            for item in payload:
                raw_date = item.get("data")
                raw_val = item.get("valor")
                if raw_date and raw_val is not None:
                    d_iso = datetime.datetime.strptime(raw_date, "%d/%m/%Y").date().isoformat()
                    val = float(str(raw_val).replace(",", "."))
                    if not math.isnan(val):
                        out[d_iso] = val
        cur = chunk_end + datetime.timedelta(days=1)
    return out


def fetch_yahoo_with_meta(ticker, start_d, end_d):
    """Fetch daily adjusted close (strictly uniform series) and currency metadata."""
    p1 = int(datetime.datetime(start_d.year, start_d.month, start_d.day, tzinfo=datetime.timezone.utc).timestamp())
    end_plus = end_d + datetime.timedelta(days=1)
    p2 = int(datetime.datetime(end_plus.year, end_plus.month, end_plus.day, tzinfo=datetime.timezone.utc).timestamp())
    quoted = urllib.parse.quote(ticker, safe="")
    url = (
        f"https://query1.finance.yahoo.com/v8/finance/chart/{quoted}"
        f"?period1={p1}&period2={p2}&interval=1d&events=history"
    )
    payload = http_get_json(url)
    chart = payload.get("chart", {})
    if chart.get("error"):
        err = chart["error"]
        raise RuntimeError(err.get("description") or err.get("code") or "Yahoo Finance error")
    results = chart.get("result") or []
    if not results:
        return {}, None

    res0 = results[0]
    meta = res0.get("meta") or {}
    raw_currency = (meta.get("currency") or "").strip()
    scale = 1.0
    if raw_currency in SUBUNIT_CURRENCIES:
        currency, scale = SUBUNIT_CURRENCIES[raw_currency]
    else:
        currency = raw_currency.upper() or None

    gmtoffset = meta.get("gmtoffset", 0) or 0
    timestamps = res0.get("timestamp") or []
    indicators = res0.get("indicators") or {}
    adj_list = (indicators.get("adjclose") or [{}])[0].get("adjclose") or []
    close_list = (indicators.get("quote") or [{}])[0].get("close") or []

    # Never mix unadjusted close bars into an adjclose series on individual gaps.
    has_adj = any(
        val is not None and math.isfinite(float(val)) and float(val) > 0.0
        for val in adj_list
    )
    chosen_list = adj_list if has_adj else close_list

    start_iso = start_d.isoformat()
    end_iso = end_d.isoformat()
    out = {}
    for idx, ts in enumerate(timestamps):
        if ts is None or idx >= len(chosen_list):
            continue
        val = chosen_list[idx]
        if val is None:
            continue
        fval = float(val)
        if not math.isfinite(fval) or fval <= 0.0:
            continue
        local_dt = datetime.datetime.fromtimestamp(ts + gmtoffset, tz=datetime.timezone.utc)
        d_iso = local_dt.date().isoformat()
        if d_iso < start_iso or d_iso > end_iso:
            continue
        out[d_iso] = fval * scale
    return strip_frozen_plateaus(out), currency


def strip_frozen_plateaus(rows, min_run=15):
    """Drop corrupted Yahoo runs where >= min_run consecutive trading days repeat the exact same close."""
    if not rows or len(rows) < min_run:
        return rows
    items = sorted(rows.items())
    cleaned = {}
    i = 0
    n = len(items)
    while i < n:
        v0 = items[i][1]
        j = i + 1
        tol = 1e-9 * max(1.0, abs(v0))
        while j < n and abs(items[j][1] - v0) <= tol:
            j += 1
        if (j - i) < min_run:
            for k in range(i, j):
                cleaned[items[k][0]] = items[k][1]
        i = j
    return cleaned


def fetch_yahoo(ticker, start_d, end_d):
    """Fetch daily adjusted close (fallback close) prices from Yahoo Finance."""
    rows, _ = fetch_yahoo_with_meta(ticker, start_d, end_d)
    return rows


def _subtract_years(ref_date, years):
    target_year = ref_date.year - years
    try:
        return ref_date.replace(year=target_year)
    except ValueError:
        return datetime.date(target_year, ref_date.month, 28)


def fetch_yahoo_with_horizon_fallback(ticker, start_d, end_d):
    """Fetch Yahoo history for [start_d, end_d], falling back 10Y->5Y->3Y->1Y if needed."""
    last_err = None
    last_curr = None
    try:
        rows, curr = fetch_yahoo_with_meta(ticker, start_d, end_d)
        last_curr = curr
        if rows:
            return rows, curr
    except Exception as exc:
        last_err = exc

    if (end_d - start_d).days > 365:
        for yrs in HORIZON_FALLBACK_YEARS:
            cand_start = _subtract_years(end_d, yrs)
            if cand_start <= start_d or cand_start >= end_d:
                continue
            try:
                rows, curr = fetch_yahoo_with_meta(ticker, cand_start, end_d)
                if curr:
                    last_curr = curr
                if rows:
                    return rows, curr
            except Exception as exc:
                last_err = exc

    if last_err is not None:
        raise last_err
    return {}, last_curr


def fetch_fx_interval(from_curr, to_curr, start_d, end_d):
    """Fetch daily historical FX rate from_curr -> to_curr with inverse fallback."""
    fc = (from_curr or "").strip().upper()
    tc = (to_curr or "").strip().upper()
    if not fc or not tc:
        raise ValueError("Empty currency code for FX interval")
    if fc == tc:
        return {}, tc

    direct_err = None
    try:
        rows, _ = fetch_yahoo_with_horizon_fallback(f"{fc}{tc}=X", start_d, end_d)
        if rows:
            return rows, tc
    except Exception as exc:
        direct_err = exc

    try:
        inv_rows, _ = fetch_yahoo_with_horizon_fallback(f"{tc}{fc}=X", start_d, end_d)
        if inv_rows:
            inverted = {d: (1.0 / v) for d, v in inv_rows.items() if v > 0.0}
            if inverted:
                return inverted, tc
    except Exception as inv_exc:
        if direct_err is None:
            direct_err = inv_exc

    if direct_err is not None:
        raise direct_err
    return {}, tc


def normalize_text(text):
    ascii_text = _strip_accents_lower(text)
    lowered = ascii_text.replace("_", " ")
    lowered = re.sub(r"\bigp-m\b", "igpm", lowered)
    return re.sub(r"\s+", " ", lowered).strip()


def _parse_br_decimal(raw):
    cleaned = raw.strip().replace(".", "").replace(",", ".")
    return float(cleaned)


def _extract_tesouro_type_and_year(candidate):
    date_match = re.search(r"\b\d{2}/\d{2}/((?:19|20)\d{2})\b", candidate)
    if date_match:
        year = int(date_match.group(1))
        type_part = candidate[: date_match.start()] + " " + candidate[date_match.end() :]
    else:
        year_matches = list(re.finditer(r"(?<!\d)((?:19|20)\d{2})(?!\d)", candidate))
        if not year_matches:
            return None, None
        ym = year_matches[-1]
        year = int(ym.group(1))
        type_part = candidate[: ym.start()] + " " + candidate[ym.end() :]

    type_part = re.sub(r"[-/]+", " ", type_part)
    norm_type = normalize_text(type_part)
    if norm_type == "tesouro renda+":
        norm_type = "tesouro renda+ aposentadoria extra"
    return norm_type, year


def parse_tesouro_history_lines(lines):
    """Parse full Tesouro Transparente historical CSV into {(norm_tipo, venc_year): {date_iso: pu}}."""
    series_map = {}
    for raw_line in lines:
        line = raw_line.strip()
        if not line or line.startswith("Tipo Titulo"):
            continue
        parts = line.split(";")
        if len(parts) < 8:
            continue
        tipo = parts[0].strip()
        venc_str = parts[1].strip()
        dbase_str = parts[2].strip()
        pu_venda_str = parts[6].strip()
        pu_base_str = parts[7].strip()

        try:
            venc_date = datetime.datetime.strptime(venc_str, "%d/%m/%Y").date()
            dbase_date = datetime.datetime.strptime(dbase_str, "%d/%m/%Y").date()
        except ValueError:
            continue

        pu = None
        for candidate_pu in (pu_venda_str, pu_base_str):
            if not candidate_pu:
                continue
            try:
                val = _parse_br_decimal(candidate_pu)
                if math.isfinite(val) and val > 0.0:
                    pu = val
                    break
            except ValueError:
                continue
        if pu is None:
            continue

        key = (normalize_text(tipo), venc_date.year)
        series_map.setdefault(key, {})[dbase_date.isoformat()] = pu
    return series_map


def fetch_tesouro_history_table(timeout=45):
    req = urllib.request.Request(
        TESOURO_CSV_URL, headers={"User-Agent": USER_AGENT, "Accept": "text/csv"}
    )
    with urllib.request.urlopen(req, timeout=timeout) as resp:
        decoded_lines = (raw.decode("utf-8-sig", errors="replace") for raw in resp)
        return parse_tesouro_history_lines(decoded_lines)


def match_tesouro_history(symbol, fullname, table):
    candidates = []
    for text in (symbol, fullname):
        cleaned = (text or "").strip()
        if cleaned and cleaned not in candidates:
            candidates.append(cleaned)

    for cand in candidates:
        norm_type, year = _extract_tesouro_type_and_year(cand)
        if not norm_type or year is None:
            continue
        if norm_type == "tesouro renda+ aposentadoria extra":
            target_years = [year + 19, year]
        elif norm_type == "tesouro educa+":
            target_years = [year + 4, year]
        else:
            target_years = [year]

        for target_year in target_years:
            hit = table.get((norm_type, target_year))
            if hit:
                return dict(hit)

    raise ValueError(
        f"Tesouro Direto historical series not found for symbol='{symbol}' fullname='{fullname}'"
    )


def fetch_sp500_brl(start_d, end_d):
    """Fetch ^GSPC multiplied by latest USDBRL=X on or before each date."""
    fx_start = start_d - datetime.timedelta(days=LOOKBACK_DAYS)
    gspc, _ = fetch_yahoo_with_horizon_fallback("^GSPC", start_d, end_d)
    usdbrl, _ = fetch_yahoo_with_horizon_fallback("USDBRL=X", fx_start, end_d)
    if not gspc or not usdbrl:
        return {}
    fx_dates = sorted(usdbrl.keys())
    out = {}
    start_iso = start_d.isoformat()
    end_iso = end_d.isoformat()
    for d_iso, sp_val in gspc.items():
        if d_iso < start_iso or d_iso > end_iso:
            continue
        pos = bisect.bisect_right(fx_dates, d_iso) - 1
        fx_key = fx_dates[pos] if pos >= 0 else fx_dates[0]
        out[d_iso] = sp_val * usdbrl[fx_key]
    return out


def _fetch_spec_interval_meta(spec, start_d, end_d, tesouro_loader=None):
    """Return (rows_dict, currency, source)."""
    if spec == "CDI":
        return fetch_cdi(start_d, end_d), "BRL", "bcb_sgs_12"
    if spec == "IPCA":
        return fetch_ipca(start_d, end_d), "BRL", "bcb_sgs_433"
    if spec == "IBOVESPA":
        rows, curr = fetch_yahoo_with_horizon_fallback("^BVSP", start_d, end_d)
        return rows, curr or "BRL", "yahoo"
    if spec == "SP500_BRL":
        return fetch_sp500_brl(start_d, end_d), "BRL", "yahoo"
    if spec.startswith("YAHOO:"):
        ticker = spec[len("YAHOO:"):].strip()
        rows, curr = fetch_yahoo_with_horizon_fallback(ticker, start_d, end_d)
        return rows, curr, "yahoo"
    if spec.startswith("FX:"):
        _, fc, tc = spec.split(":")
        rows, curr = fetch_fx_interval(fc, tc, start_d, end_d)
        return rows, curr, "yahoo_fx"
    if spec.startswith("TESOURO:"):
        sym, full = parse_tesouro_spec(spec)
        table = tesouro_loader() if tesouro_loader is not None else fetch_tesouro_history_table()
        series = match_tesouro_history(sym, full, table)
        start_iso = start_d.isoformat()
        end_iso = end_d.isoformat()
        filtered = {d: v for d, v in series.items() if start_iso <= d <= end_iso}
        return filtered, "BRL", "tesouro_direto"
    raise ValueError(f"Unsupported benchmark spec: {spec}")


def fetch_spec_interval(spec, start_d, end_d):
    """Backward-compatible wrapper returning rows_dict."""
    rows, _, _ = _fetch_spec_interval_meta(spec, start_d, end_d)
    return rows


def update_benchmark(spec, cache_dir, start_date, end_date, today=None, tesouro_loader=None):
    if today is None:
        today = datetime.date.today()
    key = spec_to_key(spec)
    cache_path = os.path.join(cache_dir, f"{key}.csv")
    lookback = 45 if spec == "IPCA" else LOOKBACK_DAYS
    trailing_overlap = 45 if spec == "IPCA" else TRAILING_OVERLAP_DAYS
    end_eff = min(end_date, today)
    start_eff = min(start_date - datetime.timedelta(days=lookback), end_eff)

    fetched_start, fetched_end, rows, meta = load_cache_with_meta(cache_path)
    prev_fetched_start = fetched_start
    prev_fetched_end = fetched_end
    prev_currency = meta.get("currency")
    latest_row_date = datetime.date.fromisoformat(max(rows.keys())) if rows else None

    missing = compute_missing_intervals(
        start_eff,
        end_eff,
        fetched_start,
        fetched_end,
        today=today,
        latest_row_date=latest_row_date,
        trailing_overlap=trailing_overlap,
        leading_overlap=LEADING_OVERLAP_DAYS,
    )

    # Backfill missing # currency metadata on legacy YAHOO/FX caches with a tiny trailing slice.
    if not missing and spec.startswith(("YAHOO:", "FX:")) and not prev_currency:
        overlap_start = max(start_eff, end_eff - datetime.timedelta(days=trailing_overlap))
        missing = [(overlap_start, end_eff)]

    if not missing:
        out = {
            "spec": spec,
            "key": key,
            "status": "cached",
            "points": len(rows),
            "added": 0,
        }
        if prev_currency:
            out["currency"] = prev_currency
        return out

    added = 0
    changed = 0
    cur_currency = prev_currency
    cur_source = meta.get("source")
    for m_start, m_end in missing:
        new_rows, fetched_curr, fetched_src = _fetch_spec_interval_meta(
            spec, m_start, m_end, tesouro_loader=tesouro_loader
        )
        if fetched_curr:
            cur_currency = fetched_curr
        if fetched_src:
            cur_source = fetched_src

        if has_historical_rescaling(spec, rows, new_rows, prev_currency=prev_currency, new_currency=cur_currency):
            full_start = min(start_eff, prev_fetched_start) if prev_fetched_start is not None else start_eff
            full_end = max(end_eff, prev_fetched_end) if prev_fetched_end is not None else end_eff
            rows, full_curr, full_src = _fetch_spec_interval_meta(
                spec, full_start, full_end, tesouro_loader=tesouro_loader
            )
            if full_curr:
                cur_currency = full_curr
            if full_src:
                cur_source = full_src
            fetched_start = full_start
            fetched_end = full_end
            added = len(rows)
            changed = len(rows)
            break

        for k, v in new_rows.items():
            prev_val = rows.get(k)
            if prev_val is None:
                added += 1
                changed += 1
            elif not math.isclose(prev_val, v, rel_tol=1e-9, abs_tol=1e-10):
                changed += 1
            rows[k] = v
        fetched_start = m_start if fetched_start is None else min(fetched_start, m_start)
        fetched_end = m_end if fetched_end is None else max(fetched_end, m_end)

    meta_changed = (cur_currency != prev_currency) or (cur_source != meta.get("source"))
    if (
        added == 0
        and changed == 0
        and not meta_changed
        and fetched_start == prev_fetched_start
        and fetched_end == prev_fetched_end
    ):
        out = {
            "spec": spec,
            "key": key,
            "status": "cached",
            "points": len(rows),
            "added": 0,
        }
        if cur_currency:
            out["currency"] = cur_currency
        return out

    new_meta = {}
    if cur_currency:
        new_meta["currency"] = cur_currency
    if cur_source:
        new_meta["source"] = cur_source
    save_cache(cache_path, fetched_start, fetched_end, rows, meta=new_meta)
    out = {
        "spec": spec,
        "key": key,
        "status": "fetched",
        "points": len(rows),
        "added": added,
    }
    if cur_currency:
        out["currency"] = cur_currency
    return out


def _make_tesouro_loader():
    lock = threading.Lock()
    state = {"loaded": False, "table": None, "error": None}

    def loader():
        with lock:
            if not state["loaded"]:
                try:
                    state["table"] = fetch_tesouro_history_table()
                except Exception as exc:
                    state["error"] = exc
                finally:
                    state["loaded"] = True
            if state["error"] is not None:
                raise state["error"]
            return state["table"]

    return loader


def main(argv=None):
    parser = argparse.ArgumentParser(description="Fetch benchmark and ticker histories into local CSV cache.")
    parser.add_argument("--cache-dir", required=True)
    parser.add_argument("--start", required=True)
    parser.add_argument("--end", required=True)
    parser.add_argument("--target-currency", default="")
    parser.add_argument("specs", nargs="+")
    args = parser.parse_args(argv)

    start_date = datetime.date.fromisoformat(args.start)
    end_date = datetime.date.fromisoformat(args.end)
    target_curr = (args.target_currency or "").strip().upper()
    tesouro_loader = _make_tesouro_loader()

    dedup_specs = []
    seen_specs = set()
    for spec in args.specs:
        if spec not in seen_specs:
            seen_specs.add(spec)
            dedup_specs.append(spec)

    def _run_spec(spec):
        try:
            return update_benchmark(
                spec, args.cache_dir, start_date, end_date, tesouro_loader=tesouro_loader
            )
        except Exception as exc:
            return {
                "spec": spec,
                "status": "error",
                "error": str(exc),
            }

    results = [None] * len(dedup_specs)
    with concurrent.futures.ThreadPoolExecutor(max_workers=6) as executor:
        future_map = {
            executor.submit(_run_spec, spec): idx
            for idx, spec in enumerate(dedup_specs)
        }
        for future in concurrent.futures.as_completed(future_map):
            results[future_map[future]] = future.result()

    if target_curr:
        extra_fx_specs = []
        for res in results:
            if res.get("status") == "error":
                continue
            spec = res.get("spec", "")
            if not spec.startswith(("YAHOO:", "TESOURO:")):
                continue
            curr = (res.get("currency") or "").strip().upper()
            if curr and curr != target_curr:
                fx_spec = f"FX:{curr}:{target_curr}"
                if fx_spec not in seen_specs:
                    seen_specs.add(fx_spec)
                    extra_fx_specs.append(fx_spec)
        if extra_fx_specs:
            with concurrent.futures.ThreadPoolExecutor(max_workers=4) as executor:
                fx_results = list(executor.map(_run_spec, extra_fx_specs))
            results.extend(fx_results)

    print(json.dumps({"results": results}))
    return 0


if __name__ == "__main__":
    sys.exit(main())
