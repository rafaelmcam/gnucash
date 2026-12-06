#!/usr/bin/env python3
"""Unit tests for incremental caching, FX conversion, and horizon fallback in benchmark-fetch.py."""

import datetime
import importlib.util
import io
import json
import os
import tempfile
import unittest
from contextlib import redirect_stdout
from unittest import mock

_MODULE_PATH = os.path.join(os.path.dirname(os.path.abspath(__file__)), "benchmark-fetch.py")
_SPEC = importlib.util.spec_from_file_location("benchmark_fetch", _MODULE_PATH)
bf = importlib.util.module_from_spec(_SPEC)
_SPEC.loader.exec_module(bf)


def _yahoo_payload(dates, adj_vals, close_vals=None, currency="USD"):
    ts = [
        int(datetime.datetime.fromisoformat(f"{d}T12:00:00+00:00").timestamp())
        for d in dates
    ]
    if close_vals is None:
        close_vals = adj_vals
    indicators = {"quote": [{"close": list(close_vals)}]}
    if adj_vals is not None:
        indicators["adjclose"] = [{"adjclose": list(adj_vals)}]
    return {
        "chart": {
            "error": None,
            "result": [
                {
                    "meta": {"currency": currency, "gmtoffset": 0},
                    "timestamp": ts,
                    "indicators": indicators,
                }
            ],
        }
    }


class BenchmarkFetchTests(unittest.TestCase):
    def test_spec_keys_and_tesouro_normalization(self):
        self.assertEqual(bf.spec_to_key("CDI"), "CDI")
        self.assertEqual(bf.spec_to_key("YAHOO:VWRA.L"), "YAHOO_VWRA.L")
        self.assertEqual(bf.spec_to_key("FX:usd:brl"), "FX_USD_BRL")
        self.assertEqual(
            bf.spec_to_key("TESOURO:Tesouro IPCA+ 2045|Tesouro IPCA+ com Juros Semestrais 2045"),
            "TESOURO_tesouro_ipca_2045",
        )

    def test_subunit_currency_scaling_and_no_adjclose_mixing(self):
        with mock.patch.object(
            bf,
            "http_get_json",
            return_value=_yahoo_payload(
                ["2024-01-02", "2024-01-03", "2024-01-04"],
                [10000.0, None, 10200.0],
                close_vals=[10050.0, 99999.0, 10250.0],
                currency="GBp",
            ),
        ):
            rows, curr = bf.fetch_yahoo_with_meta(
                "TEST.L", datetime.date(2024, 1, 1), datetime.date(2024, 1, 5)
            )
        self.assertEqual(curr, "GBP")
        self.assertAlmostEqual(rows["2024-01-02"], 100.0)
        self.assertAlmostEqual(rows["2024-01-04"], 102.0)
        # Missing bar in adjclose must NOT mix unadjusted close value 999.99
        self.assertNotIn("2024-01-03", rows)

    def test_incremental_leading_and_trailing_cache_reuse(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            calls = []

            def fake_http(url, headers=None, timeout=20):
                calls.append(url)
                # Return consistent adjclose series across entire 2020..2026
                all_dates = [
                    "2020-01-02",
                    "2022-06-01",
                    "2024-01-02",
                    "2024-01-04",
                    "2025-12-01",
                    "2026-06-01",
                ]
                vals = [50.0, 70.0, 100.0, 101.0, 120.0, 130.0]
                return _yahoo_payload(all_dates, vals, currency="BRL")

            with mock.patch.object(bf, "http_get_json", side_effect=fake_http):
                # 1. Seed 2024-01-02..2025-12-01
                r1 = bf.update_benchmark(
                    "YAHOO:IVVB11.SA",
                    tmpdir,
                    datetime.date(2024, 1, 10),
                    datetime.date(2025, 12, 1),
                    today=datetime.date(2026, 6, 1),
                )
                self.assertEqual(r1["status"], "fetched")
                self.assertEqual(r1["currency"], "BRL")
                self.assertEqual(len(calls), 1)

                # 2. Same window -> pure cache hit (0 HTTP calls)
                r2 = bf.update_benchmark(
                    "YAHOO:IVVB11.SA",
                    tmpdir,
                    datetime.date(2024, 1, 10),
                    datetime.date(2025, 12, 1),
                    today=datetime.date(2026, 6, 1),
                )
                self.assertEqual(r2["status"], "cached")
                self.assertEqual(len(calls), 1)

                # 3. Extend earlier to 2020 AND later to 2026 -> merges cleanly without full reset
                r3 = bf.update_benchmark(
                    "YAHOO:IVVB11.SA",
                    tmpdir,
                    datetime.date(2020, 1, 10),
                    datetime.date(2026, 6, 1),
                    today=datetime.date(2026, 6, 1),
                )
                self.assertEqual(r3["status"], "fetched")
                self.assertGreater(r3["added"], 0)
                f_s, f_e, rows, meta = bf.load_cache_with_meta(
                    os.path.join(tmpdir, "YAHOO_IVVB11.SA.csv")
                )
                self.assertIn("2020-01-02", rows)
                self.assertIn("2026-06-01", rows)
                self.assertEqual(meta.get("earliest_available"), "2020-01-02")
                self.assertLessEqual(f_s, datetime.date(2020, 1, 1))
                self.assertEqual(f_e, datetime.date(2026, 6, 1))

    def test_rescaling_on_leading_seam_triggers_uniform_full_refetch(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            cache_path = os.path.join(tmpdir, "YAHOO_PETR4.SA.csv")
            # Cached window 2024..2025 with pre-dividend un-adjusted prices
            bf.save_cache(
                cache_path,
                datetime.date(2024, 1, 1),
                datetime.date(2025, 1, 10),
                {"2024-01-03": 40.0, "2024-06-03": 42.0, "2025-01-03": 44.0},
                meta={"currency": "BRL", "source": "yahoo"},
            )

            seen_queries = []

            def fake_fetch(ticker, s_d, e_d):
                seen_queries.append((s_d, e_d))
                # Dividend adjustment rescaled all historical prices by ~0.8x
                all_rows = {
                    "2021-01-04": 20.0,
                    "2024-01-03": 32.0,
                    "2024-06-03": 33.6,
                    "2025-01-03": 35.2,
                }
                s_iso, e_iso = s_d.isoformat(), e_d.isoformat()
                return {d: v for d, v in all_rows.items() if s_iso <= d <= e_iso}, "BRL"

            with mock.patch.object(bf, "fetch_yahoo_with_meta", side_effect=fake_fetch):
                res = bf.update_benchmark(
                    "YAHOO:PETR4.SA",
                    tmpdir,
                    datetime.date(2021, 1, 10),
                    datetime.date(2025, 1, 10),
                    today=datetime.date(2025, 1, 10),
                )

            self.assertEqual(res["status"], "fetched")
            # Second call in fake_fetch must have covered the entire union 2021..2025
            self.assertGreaterEqual(len(seen_queries), 2)
            self.assertLessEqual(seen_queries[-1][0], datetime.date(2021, 1, 1))
            self.assertEqual(seen_queries[-1][1], datetime.date(2025, 1, 10))
            _, _, rows, _ = bf.load_cache_with_meta(cache_path)
            self.assertAlmostEqual(rows["2021-01-04"], 20.0)
            self.assertAlmostEqual(rows["2024-06-03"], 33.6)
            self.assertAlmostEqual(rows["2025-01-03"], 35.2)

    def test_horizon_fallback_10y_to_3y_and_no_refetch_after(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            calls = []

            def fake_yahoo_meta(ticker, s_d, e_d):
                calls.append((s_d, e_d))
                # Fail / return empty if requested start is older than ~3.5Y before end
                if (e_d - s_d).days > 1300:
                    raise RuntimeError("No data for requested range")
                return {"2023-06-15": 110.0, "2026-06-01": 150.0}, "USD"

            with mock.patch.object(bf, "fetch_yahoo_with_meta", side_effect=fake_yahoo_meta):
                r1 = bf.update_benchmark(
                    "YAHOO:NEWETF.US",
                    tmpdir,
                    datetime.date(2016, 6, 1),
                    datetime.date(2026, 6, 1),
                    today=datetime.date(2026, 6, 1),
                )
                self.assertEqual(r1["status"], "fetched")
                # Fallback ladder should succeed at 3Y
                self.assertGreater(len(calls), 1)
                calls_after_first = len(calls)

                # Subsequent 10Y request must hit cache directly without retrying Yahoo
                r2 = bf.update_benchmark(
                    "YAHOO:NEWETF.US",
                    tmpdir,
                    datetime.date(2016, 6, 1),
                    datetime.date(2026, 6, 1),
                    today=datetime.date(2026, 6, 1),
                )
                self.assertEqual(r2["status"], "cached")
                self.assertEqual(len(calls), calls_after_first)

    def test_fx_inverse_and_main_target_currency_dedup(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            fetched_tickers = []

            def fake_yahoo_meta(ticker, s_d, e_d):
                fetched_tickers.append(ticker)
                if ticker in ("VWRA.L", "QQQ"):
                    return {"2025-01-02": 100.0, "2025-02-03": 105.0}, "USD"
                if ticker == "USDBRL=X":
                    raise RuntimeError("direct FX failed")
                if ticker == "BRLUSD=X":
                    return {"2025-01-02": 0.2, "2025-02-03": 0.19}, "USD"
                raise AssertionError(f"Unexpected ticker {ticker}")

            stdout_buf = io.StringIO()
            with mock.patch.object(bf, "http_get_json", return_value=[]):
                with mock.patch.object(bf, "fetch_yahoo_with_meta", side_effect=fake_yahoo_meta):
                    with redirect_stdout(stdout_buf):
                        rc = bf.main([
                            "--cache-dir", tmpdir,
                            "--start", "2025-01-01",
                            "--end", "2025-02-05",
                            "--target-currency", "BRL",
                            "YAHOO:VWRA.L",
                            "YAHOO:QQQ",
                        ])
            self.assertEqual(rc, 0)
            payload = json.loads(stdout_buf.getvalue())
            keys = [r.get("key") for r in payload["results"]]
            self.assertIn("YAHOO_VWRA.L", keys)
            self.assertIn("YAHOO_QQQ", keys)
            self.assertEqual(keys.count("FX_USD_BRL"), 1)
            _, _, fx_rows, fx_meta = bf.load_cache_with_meta(
                os.path.join(tmpdir, "FX_USD_BRL.csv")
            )
            self.assertAlmostEqual(fx_rows["2025-01-02"], 5.0)
            self.assertEqual(fx_meta.get("currency"), "BRL")

    def test_tesouro_history_parsing_and_rendaplus_matching(self):
        lines = [
            "Tipo Titulo;Data Vencimento;Data Base;Taxa Compra;Taxa Venda;PU Compra;PU Venda;PU Base",
            "Tesouro IPCA+ com Juros Semestrais;15/05/2045;02/01/2020;3,50;3,62;4123,45;4120,10;4121,00",
            "Tesouro IPCA+ com Juros Semestrais;15/05/2045;03/01/2020;3,51;3,63;4130,00;4128,00;4129,00",
            "Tesouro Renda+ Aposentadoria Extra;15/12/2084;02/01/2023;6,10;6,22;500,00;498,50;499,00",
        ]
        table = bf.parse_tesouro_history_lines(lines)
        ipca = bf.match_tesouro_history(
            "Tesouro IPCA+ 2045",
            "Tesouro IPCA+ com Juros Semestrais 2045",
            table,
        )
        self.assertAlmostEqual(ipca["2020-01-02"], 4120.10)
        self.assertAlmostEqual(ipca["2020-01-03"], 4128.00)
        renda = bf.match_tesouro_history("Tesouro Renda+ 2065", "Tesouro Renda+ 2065", table)
        self.assertAlmostEqual(renda["2023-01-02"], 498.50)

    def test_strip_frozen_yahoo_plateaus(self):
        # 20 identical consecutive days should be stripped, preserving normal dates
        raw = {
            "2022-01-03": 64.10,
            "2022-01-04": 64.55,
            **{f"2025-06-{d:02d}": 63.63 for d in range(1, 21)},
            "2026-01-08": 97.49,
            "2026-01-09": 97.80,
        }
        cleaned = bf.strip_frozen_plateaus(raw, min_run=15)
        self.assertIn("2022-01-03", cleaned)
        self.assertIn("2022-01-04", cleaned)
        self.assertIn("2026-01-08", cleaned)
        self.assertIn("2026-01-09", cleaned)
        self.assertNotIn("2025-06-10", cleaned)


if __name__ == "__main__":
    unittest.main()
