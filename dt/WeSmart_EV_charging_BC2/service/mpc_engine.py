"""MPC engine behind the same HTTP contract as the trained-model engine.

`MpcBundle` is a drop-in alternative to `ModelBundle`: same `decide(payload)` and `health()`,
so `inference_server.py`'s parsing, validation and error handling are shared and the request
and response formats are identical to the RL service. The only visible differences are how
many forward-looking values a request carries (see `/health`: `prices_required`,
`pv_required`) and `engine: "mpc"`.

Per call it runs ONE receding-horizon MPC step via `mpc_decide()`: plan from `now` to the last
departure, commit only the interval starting at `now`, discard the rest. The 15-minute loop is
the caller's (a tick, or a car arriving mid-interval — both are fine, the grid is built from
`now`, so a call at 10:38 decides the 10:38-10:45 stub correctly).

Stateless, like the RL engine: every request carries the full current picture
(`remaining_kwh`, `hours_to_departure` per station) and nothing is remembered between calls.

Configuration comes from the environment, so no trained model is needed:
    MPC_PRICE_QUARTERS      how many consecutive 15-min prices a request must send (default 96 = 24 h)
    MPC_PV_QUARTERS         same for the PV forecast (default 96); ignored unless MPC_HAS_PV
    MPC_HAS_PV              1 to require a `pv_forecast` (net of building consumption)
    MPC_BATTERY_QUARTERS    same for the battery forecast (default 96); ignored unless MPC_HAS_BATTERY
    MPC_HAS_BATTERY         1 to require a `battery_forecast` (free kWh available from storage;
                            this service does not decide how/when the battery itself is charged)
    MPC_DEFAULT_POWER_KW    charging power when a station does not state its own (default 9.0)
    MPC_SITE_MAX_POWER_KW   optional cap on total power across all EVs (unset = no cap)
    MPC_CHARGING_EFFICIENCY AC/DC conversion loss, in (0, 1] (default 1.0 = no loss modelled)
    MPC_TIME_LIMIT_S        solver time limit per call (default 10)
    PRICE_API_BASE          Trading Manager base URL (e.g. http://localhost:11001). If set, a
                            request that omits 'prices' gets them fetched from the TM instead of
                            being rejected; a request that still sends 'prices' uses those as before.
    PRICE_MARKET_ID         Trading Manager market id to fetch from (default 2)
"""
from __future__ import annotations

import logging
import os
from datetime import datetime, timedelta

import requests

from service.errors import StateBuilderError
from src.mpc.mpc import SLOT, EVSession, mpc_decide, slot_start

INTERVAL_MINUTES = 15


def _env_float(name: str, default: float | None) -> float | None:
    raw = os.environ.get(name)
    return default if raw is None or raw == "" else float(raw)


def _env_int(name: str, default: int) -> int:
    raw = os.environ.get(name)
    return default if raw is None or raw == "" else int(raw)


class MpcBundle:
    """Answers /decide by solving one MPC step. No model, no weights, no torch."""

    def __init__(self, price_quarters: int = 96, pv_quarters: int = 96, has_pv: bool = False,
                 battery_quarters: int = 96, has_battery: bool = False,
                 default_power_kw: float = 9.0, site_max_power_kw: float | None = None,
                 charging_efficiency: float = 1.0, time_limit_s: float = 10.0,
                 price_api_base: str | None = None, price_market_id: int = 2):
        if not 0 < charging_efficiency <= 1:
            raise ValueError(f"charging_efficiency must be in (0, 1], got {charging_efficiency}")
        self.price_quarters = price_quarters
        self.pv_quarters = pv_quarters
        self.has_pv = has_pv
        self.battery_quarters = battery_quarters
        self.has_battery = has_battery
        self.default_power_kw = default_power_kw
        self.site_max_power_kw = site_max_power_kw
        self.charging_efficiency = charging_efficiency
        self.time_limit_s = time_limit_s
        self.price_api_base = price_api_base.rstrip("/") if price_api_base else None
        self.price_market_id = price_market_id

    @classmethod
    def from_env(cls) -> "MpcBundle":
        return cls(price_quarters=_env_int("MPC_PRICE_QUARTERS", 96),
                   pv_quarters=_env_int("MPC_PV_QUARTERS", 96),
                   has_pv=os.environ.get("MPC_HAS_PV", "0").lower() in ("1", "true", "yes"),
                   battery_quarters=_env_int("MPC_BATTERY_QUARTERS", 96),
                   has_battery=os.environ.get("MPC_HAS_BATTERY", "0").lower() in ("1", "true", "yes"),
                   default_power_kw=_env_float("MPC_DEFAULT_POWER_KW", 9.0),
                   site_max_power_kw=_env_float("MPC_SITE_MAX_POWER_KW", None),
                   charging_efficiency=_env_float("MPC_CHARGING_EFFICIENCY", 1.0),
                   time_limit_s=_env_float("MPC_TIME_LIMIT_S", 10.0),
                   price_api_base=os.environ.get("PRICE_API_BASE") or None,
                   price_market_id=_env_int("PRICE_MARKET_ID", 2))

    # -- request handling ---------------------------------------------------

    def decide(self, payload: dict) -> dict:
        if "timestamp" not in payload:
            raise StateBuilderError("'timestamp' is required")
        ts_raw = payload["timestamp"]
        try:
            now = datetime.fromisoformat(ts_raw)
        except (TypeError, ValueError) as e:
            raise StateBuilderError(f"'timestamp' must be ISO-8601: {e}") from e

        stations = payload.get("stations")
        if not isinstance(stations, list) or not stations:
            raise StateBuilderError("'stations' must be a non-empty list")

        raw_prices = payload.get("prices")
        if raw_prices is not None:
            prices = self._series(raw_prices, "prices", self.price_quarters, now)
        else:
            start = slot_start(now)
            prices = self._fetch_prices(start, start + self.price_quarters * SLOT)
        pv = None
        if self.has_pv:
            pv = self._series(payload.get("pv_forecast"), "pv_forecast", self.pv_quarters, now)
        elif payload.get("pv_forecast"):
            raise StateBuilderError("this service is configured without PV; drop 'pv_forecast'")
        battery = None
        if self.has_battery:
            battery = self._series(payload.get("battery_forecast"), "battery_forecast",
                                   self.battery_quarters, now)
        elif payload.get("battery_forecast"):
            raise StateBuilderError(
                "this service is configured without a battery; drop 'battery_forecast'")

        evs, ids = [], []
        for i, st in enumerate(stations):
            if "station_id" not in st:
                raise StateBuilderError(f"stations[{i}] is missing 'station_id'")
            try:
                sid = int(st["station_id"])
            except (TypeError, ValueError):
                raise StateBuilderError(f"stations[{i}].station_id must be an integer")
            ids.append(sid)
            if not bool(st.get("present", False)):
                continue
            missing = [k for k in ("remaining_kwh", "hours_to_departure") if k not in st]
            if missing:
                raise StateBuilderError(
                    f"station_id {sid}: present station is missing {', '.join(missing)}")
            try:
                remaining = float(st["remaining_kwh"])
                hours_left = float(st["hours_to_departure"])
                power = float(st.get("max_power_kw", self.default_power_kw))
            except (TypeError, ValueError):
                raise StateBuilderError(
                    f"station_id {sid}: remaining_kwh / hours_to_departure / max_power_kw must be numbers")
            if remaining < 0 or hours_left < 0 or power <= 0:
                raise StateBuilderError(
                    f"station_id {sid}: remaining_kwh and hours_to_departure must be >= 0, max_power_kw > 0")
            # nothing to deliver, or no time left: no decision to make
            if remaining <= 0 or hours_left <= 0:
                continue
            evs.append(EVSession(ev_id=str(sid), charger_id=str(sid), arrival_time=now,
                                 departure_time=now + timedelta(hours=hours_left),
                                 energy_needed_kwh=remaining, max_charging_power_kw=power))

        charge = {sid: 0 for sid in ids}
        if evs:  # no connected EV that needs energy -> nothing to solve, everything stays 0
            result = mpc_decide(evs, prices, now, site_max_power_kw=self.site_max_power_kw,
                                pv_forecast=pv, battery_forecast=battery,
                                charging_efficiency=self.charging_efficiency,
                                time_limit_s=self.time_limit_s)
            decisions = result.get("decisions") or {}
            if not decisions:
                # no solution at all (e.g. a site cap makes it infeasible): charge everything
                # that needs energy rather than returning nothing
                logging.warning("MPC returned no decision (status=%s); charging all connected EVs",
                                result.get("status"))
                for ev in evs:
                    charge[int(ev.ev_id)] = 1
            else:
                for ev_id, value in decisions.items():
                    charge[int(ev_id)] = int(value)

        return {"timestamp": ts_raw,
                "decisions": [{"station_id": sid, "charge": charge[sid]} for sid in ids]}

    def _series(self, values, field: str, count: int, now: datetime) -> dict:
        """Turn a list of consecutive 15-min values starting at `now` into a slot-keyed mapping."""
        if values is None:
            raise StateBuilderError(f"'{field}' with {count} values is required")
        if not isinstance(values, list):
            raise StateBuilderError(f"'{field}' must be a list")
        if len(values) != count:
            raise StateBuilderError(
                f"'{field}' must have exactly {count} consecutive quarter-hour values "
                f"starting at 'timestamp' (got {len(values)})")
        try:
            floats = [float(v) for v in values]
        except (TypeError, ValueError) as e:
            raise StateBuilderError(f"'{field}' must all be numbers: {e}") from e
        first = slot_start(now)
        return {first + k * SLOT: v for k, v in enumerate(floats)}

    def _fetch_prices(self, start: datetime, end: datetime) -> dict:
        """EUR/kWh per 15-min slot in [start, end), fetched from the Trading Manager.

        Mirrors EWH_EV_charging_BC7/run_mpc_service.py's fetch_prices(): the TM's `ts` is the END
        of the quarter hour(s) a row covers (`isp_len` of them, all at that row's price - the TM
        merges consecutive quarters that share a price into one row instead of sending `isp_len`
        separate ones); sequence 1 wins when two sequences cover the same slot. A slot the
        day-ahead market hasn't published yet gets the price of the same quarter hour on the most
        recent earlier day that has one (up to 7 days back).

        `start`/`end` are naive local wall-clock, same convention as the rest of this service;
        `datetime.timestamp()`/`fromtimestamp()` resolve that against the container's OS
        timezone, so Dockerfile.mpc pins `TZ=Europe/Brussels` (+ tzdata) — without it the
        container defaults to UTC and every price read is off by the local UTC offset
        (1h winter, 2h summer CEST).

        ponytail: a deployment spanning multiple timezones needs real tz-aware datetimes
        instead of relying on the container's single OS timezone.
        """
        if not self.price_api_base:
            raise StateBuilderError(
                "'prices' was omitted and PRICE_API_BASE is not configured; either send "
                "'prices' explicitly or set PRICE_API_BASE to a Trading Manager URL")
        ms = lambda dt: int(dt.timestamp() * 1000)  # noqa: E731
        url = (f"{self.price_api_base}/api/market/{self.price_market_id}/offer"
               f"?ts_from={ms(start - timedelta(days=2))}&ts_to={ms(end)}")
        response = requests.get(url, timeout=10)
        response.raise_for_status()

        known: dict[datetime, float] = {}
        for r in response.json():
            if r.get("ts") is None or r.get("cost") is None:
                continue
            end = datetime.fromtimestamp(int(r["ts"]) / 1000)
            price = float(r["cost"]) / 1000.0  # EUR/MWh -> EUR/kWh
            is_seq1 = str(r.get("sequence")) == "1"
            # isp_len > 1: this one row's price covers several consecutive quarter hours,
            # ending at `ts` (not just the last one) - fill all of them, or the earlier
            # quarters silently fall back to the stale-price lookup below.
            for k in range(int(r.get("isp_len") or 1)):
                slot = end - (k + 1) * SLOT
                if is_seq1 or slot not in known:
                    known[slot] = price

        prices, t = {}, start
        while t < end:
            same_time = (t - timedelta(days=d) for d in range(8))
            price = next((known[x] for x in same_time if x in known), None)
            if price is None:
                raise StateBuilderError(
                    f"no price from the Trading Manager for {t.isoformat()} or the same time "
                    f"in the past week ({url})")
            prices[t] = price
            t += SLOT
        return prices

    def health(self) -> dict:
        return {
            "status": "ok",
            "engine": "mpc",
            "station_ids": None,          # station-agnostic: any id may be sent
            "power_kw": self.default_power_kw,
            "prices_required": self.price_quarters,
            "has_pv": self.has_pv,
            "pv_required": self.pv_quarters if self.has_pv else 0,
            "has_battery": self.has_battery,
            "battery_required": self.battery_quarters if self.has_battery else 0,
            "interval_minutes": INTERVAL_MINUTES,
            "site_max_power_kw": self.site_max_power_kw,
            "charging_efficiency": self.charging_efficiency,
            "time_limit_s": self.time_limit_s,
        }
