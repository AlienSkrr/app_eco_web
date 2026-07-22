import argparse
import os
import re
from datetime import datetime, timezone
from pathlib import Path
from typing import Dict, Iterable, Iterator, List, Optional, Tuple

import pandas as pd
from sqlalchemy import (
    Column,
    DateTime,
    Float,
    Integer,
    Index,
    MetaData,
    String,
    Table,
    Text,
    create_engine,
    text,
)

# ASCII-only literals with Unicode escapes where needed.
DATE_MARKERS = [
    "\u0434\u0430\u0442\u0430",  # date
    "date",
]

UNIT_MARKERS_MG = [
    "\u043c\u0433/\u043c3",
    "\u043c\u0433/\u043c\u00b3",
    "\u043c\u0433/\u043a\u0443\u0431.\u043c",
]
UNIT_MARKERS_UG = [
    "\u043c\u043a\u0433/\u043c3",
    "\u043c\u043a\u0433/\u043c\u00b3",
    "\u043c\u043a\u0433/\u043a\u0443\u0431.\u043c",
]
UNIT_MARKERS_OTHER = [
    "\u043c/\u0441",  # m/s
    "\u0433\u0440\u0430\u0434",  # grad / degrees
    "ppm",
    "ppb",
]

PLACEHOLDER_STRINGS = {"", "-", "\u2014", "nan", "none"}

STATION_CODE_RE = re.compile(
    r"\u041f\u041d\u0417[\s\-\u2116]*\d+", re.IGNORECASE
)  # PNZ-1
TZA_CODE_RE = re.compile(r"\u0422\u0417\u0410[\s\-\u2116]*\d+", re.IGNORECASE)  # TZA-1
STATION_NUM_RE = re.compile(r"\u2116\s*\d+", re.IGNORECASE)  # No3
POST_NUM_RE = re.compile(
    r"\u043f\u043e\u0441\u0442\s*\u2116?\s*(\d+)", re.IGNORECASE
)  # 6
CITY_RE = re.compile(r"(?:\u0433|\u043f)\.\s*([^,]+)", re.IGNORECASE)  # g. / p.
META_CITY = "\u0433\u043e\u0440\u043e\u0434"  # city
META_POST = "\u043f\u043e\u0441\u0442"  # post
META_STATION_CODE_KEYS = [
    "\u2116 \u043f\u043d\u0437",
    "\u2116\u043f\u043d\u0437",
    "\u043d\u043e\u043c\u0435\u0440 \u043f\u043d\u0437",
    "\u043f\u043d\u0437 \u2116",
]
META_ADDRESS_KEYS = [
    "\u0430\u0434\u0440\u0435\u0441 \u043f\u043d\u0437",
    "\u0430\u0434\u0440\u0435\u0441 \u043f\u043e\u0441\u0442\u0430",
    "\u0430\u0434\u0440\u0435\u0441 \u0441\u0442\u0430\u043d\u0446\u0438\u0438",
]
META_CITY_KEYS = [
    META_CITY,
    "\u043d\u0430\u0441\u0435\u043b\u0435\u043d\u043d\u044b\u0439 \u043f\u0443\u043d\u043a\u0442",
]
ADDRESS_MARKERS = [
    "\u0443\u043b",
    "\u0443\u043b.",
    "\u0443\u043b\u0438\u0446",
    "\u043f\u0440",
    "\u043f\u0440.",
    "\u043f\u0440\u043e\u0441\u043f",
    "\u0431\u0443\u043b\u044c\u0432\u0430\u0440",
    "\u043a\u0432\u0430\u0440\u0442\u0430\u043b",
    "\u043c\u0438\u043a\u0440\u043e\u0440\u0430\u0439",
]
CITY_HINTS = [
    ("\u0431\u0443\u043b\u044c\u0432\u0430\u0440 \u0430\u0431\u0430\u044f, 14", "\u0410\u044f\u0433\u043e\u0437"),
    ("\u0431\u0443\u043b\u044c\u0432\u0430\u0440 \u0430\u0431\u0430\u044f 14", "\u0410\u044f\u0433\u043e\u0437"),
    ("\u0430\u044f\u0433\u043e\u0437", "\u0410\u044f\u0433\u043e\u0437"),
    ("\u0430\u0443\u044d\u0437\u043e\u0432\u043e", "\u0410\u0443\u044d\u0437\u043e\u0432\u043e"),
    ("\u0441\u0430\u0434\u0443\u0430\u043a\u0430\u0441\u043e\u0432\u0430, 90", "\u0410\u0443\u044d\u0437\u043e\u0432\u043e"),
    ("\u0441\u0430\u0434\u0443\u0430\u043a\u0430\u0441\u043e\u0432\u0430 90", "\u0410\u0443\u044d\u0437\u043e\u0432\u043e"),
    ("\u043c\u0438\u0440\u0430, 90", "\u0410\u0443\u044d\u0437\u043e\u0432\u043e"),
    ("\u043c\u0438\u0440\u0430 90", "\u0410\u0443\u044d\u0437\u043e\u0432\u043e"),
    ("\u043d\u0430\u0439\u043c\u0430\u043d\u0431\u0430\u0435\u0432\u0430", "\u0421\u0435\u043c\u0435\u0439"),
    ("\u0440\u044b\u0441\u043a\u0443\u043b\u043e\u0432\u0430", "\u0421\u0435\u043c\u0435\u0439"),
    ("\u0434\u0435\u043a\u043e\u0440\u0430\u0442\u0438\u0432\u043d", "\u0421\u0435\u043c\u0435\u0439"),
    ("343 \u043a\u0432\u0430\u0440\u0442\u0430\u043b", "\u0421\u0435\u043c\u0435\u0439"),
    ("\u0441\u0435\u043c\u0435\u0439", "\u0421\u0435\u043c\u0435\u0439"),
    ("\u043a\u043b\u0438\u043d\u043a\u0430, 7", "\u0420\u0438\u0434\u0434\u0435\u0440"),
    ("\u043e\u0441\u0442\u0440\u043e\u0432\u0441\u043a", "\u0420\u0438\u0434\u0434\u0435\u0440"),
    ("\u0441\u0435\u043c\u0438\u043f\u0430\u043b\u0430\u0442\u0438\u043d", "\u0420\u0438\u0434\u0434\u0435\u0440"),
    ("\u043f\u0440. \u0430\u0431\u0430\u044f, 13", "\u0420\u0438\u0434\u0434\u0435\u0440"),
    ("\u043f\u0440 \u0430\u0431\u0430\u044f 13", "\u0420\u0438\u0434\u0434\u0435\u0440"),
    ("9 \u043c\u0430\u044f, 7", "\u0420\u0438\u0434\u0434\u0435\u0440"),
    ("9 \u043c\u0430\u044f 7", "\u0420\u0438\u0434\u0434\u0435\u0440"),
    ("\u0440\u0438\u0434\u0434\u0435\u0440", "\u0420\u0438\u0434\u0434\u0435\u0440"),
    ("\u0430\u0441\u0442\u0430\u043d\u0430, 78", "\u0410\u043b\u0442\u0430\u0439"),
    ("\u0430\u0441\u0442\u0430\u043d\u0430 78", "\u0410\u043b\u0442\u0430\u0439"),
    ("\u0430\u043b\u0442\u0430\u0439", "\u0410\u043b\u0442\u0430\u0439"),
    ("\u043f\u043e\u043f\u043e\u0432\u0438\u0447\u0430, 11", "\u0413\u043b\u0443\u0431\u043e\u043a\u043e\u0435"),
    ("\u043f\u043e\u043f\u043e\u0432\u0438\u0447\u0430 11", "\u0413\u043b\u0443\u0431\u043e\u043a\u043e\u0435"),
    ("\u0433\u043b\u0443\u0431\u043e\u043a\u043e\u0435", "\u0413\u043b\u0443\u0431\u043e\u043a\u043e\u0435"),
    ("\u0430\u043d\u0430\u0442\u043e\u043b\u0438\u044f \u0438\u0432\u0430\u043d\u043e\u0432\u0430", "\u0428\u0435\u043c\u043e\u043d\u0430\u0438\u0445\u0430"),
    ("\u0448\u0435\u043c\u043e\u043d\u0430\u0438\u0445", "\u0428\u0435\u043c\u043e\u043d\u0430\u0438\u0445\u0430"),
    ("\u043b\u044c\u0432\u0430 \u0442\u043e\u043b\u0441\u0442\u043e\u0433\u043e", "\u0423\u0441\u0442\u044c-\u041a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a"),
    ("\u0441\u0435\u0440\u0438\u043a\u0431\u0430\u0435\u0432\u0430", "\u0423\u0441\u0442\u044c-\u041a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a"),
    ("\u0440\u0430\u0431\u043e\u0447\u0430\u044f, 6", "\u0423\u0441\u0442\u044c-\u041a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a"),
    ("\u0448\u0438\u0440\u043e\u043a\u0430\u044f, 44", "\u0423\u0441\u0442\u044c-\u041a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a"),
    ("\u043a\u0430\u0439\u0441\u0435\u043d\u043e\u0432\u0430", "\u0423\u0441\u0442\u044c-\u041a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a"),
    ("\u043d\u0430\u0437\u0430\u0440\u0431\u0430\u0435\u0432\u0430, 83", "\u0423\u0441\u0442\u044c-\u041a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a"),
    ("\u0442\u044b\u043d\u044b\u0448\u043f\u0430\u0435\u0432", "\u0423\u0441\u0442\u044c-\u041a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a"),
    ("\u0435\u0433\u043e\u0440\u043e\u0432\u0430, 6", "\u0423\u0441\u0442\u044c-\u041a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a"),
    ("\u0443\u0442\u0435\u043f\u043e\u0432\u0430", "\u0423\u0441\u0442\u044c-\u041a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a"),
    ("\u0441\u0430\u0442\u043f\u0430\u0435\u0432\u0430, 12", "\u0423\u0441\u0442\u044c-\u041a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a"),
    ("\u0443-\u043a\u0430", "\u0423\u0441\u0442\u044c-\u041a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a"),
    ("\u0443\u043a\u0430", "\u0423\u0441\u0442\u044c-\u041a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a"),
    ("\u0443\u0441\u0442\u044c-\u043a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a", "\u0423\u0441\u0442\u044c-\u041a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a"),
]

MONTH_WORDS_RE = re.compile(
    r"\b(?:\u044f\u043d\u0432\u0430\u0440\u044c|\u0444\u0435\u0432\u0440\u0430\u043b\u044c|"
    r"\u043c\u0430\u0440\u0442|\u0430\u043f\u0440\u0435\u043b\u044c|\u043c\u0430\u0439|"
    r"\u0438\u044e\u043d\u044c|\u0438\u044e\u043b\u044c|\u0430\u0432\u0433\u0443\u0441\u0442|"
    r"\u0441\u0435\u043d\u0442\u044f\u0431\u0440\u044c|\u043e\u043a\u0442\u044f\u0431\u0440\u044c|"
    r"\u043d\u043e\u044f\u0431\u0440\u044c|\u0434\u0435\u043a\u0430\u0431\u0440\u044c)\b.*$",
    re.IGNORECASE,
)
GENERIC_PLACE_RE = re.compile(
    r"\b(?:\u0448\u0430\u0431\u043b\u043e\u043d|"
    r"\u043a\u043e\u043e\u0440\u0434\u0438\u043d\u0430\u0442\u043d\u044b\u0439\s+\u043d\u043e\u043c\u0435\u0440|"
    r"\u0434\u0430\u043d\u043d\u044b\u0435\s+\u0437\u0430\s+\u043c\u0435\u0441\u044f\u0446|"
    r"\u0434\u0430\u043d\u043d\u044b\u0435|"
    r"\u0438\u0441\u0445\u043e\u0434\u043d\u0438\u043a\u0438?|"
    r"\u0432\u043e\u0437\u0434\u0443\u0445)\b.*$",
    re.IGNORECASE,
)

GENERIC_SHEET_RE = re.compile(
    r"^(?:\d+|sheet\s*\d+|\u043b\u0438\u0441\u0442\s*\d+|"
    r"\u0434\u0430\u043d\u043d\u044b\u0435\s+\u0437\u0430\s+\u043c\u0435\u0441\u044f\u0446|"
    r"\u0444\u0430\u043a\u0442\u0438\u0447\u0435\u0441\u043a\u0438\u0435\s+\u0434\u0430\u043d\u043d\u044b\u0435(?:\s+\u0437\u0430\s+.+)?|"
    r"\u0441\u043f\u0438\u0441\u043e\u043a\s+\u043f\u043e\u0441\u0442\u043e\u0432)$",
    re.IGNORECASE,
)


def normalize_cell(value: object) -> str:
    if pd.isna(value):
        return ""
    return str(value).strip().lower()


def is_blank(value: object) -> bool:
    if pd.isna(value):
        return True
    if isinstance(value, str) and value.strip() == "":
        return True
    return False


def looks_like_unit(text: str) -> bool:
    t = text.lower()
    if any(marker in t for marker in UNIT_MARKERS_MG):
        return True
    if any(marker in t for marker in UNIT_MARKERS_UG):
        return True
    if any(marker in t for marker in UNIT_MARKERS_OTHER):
        return True
    if "/" in t and any(ch.isalpha() for ch in t):
        return True
    if "\u00b0c" in t or "\u00b0\u0441" in t:
        return True
    return False


def normalize_unit(text: str) -> Optional[str]:
    t = normalize_cell(text)
    if not t:
        return None
    if any(marker in t for marker in UNIT_MARKERS_MG):
        return "mg/m3"
    if any(marker in t for marker in UNIT_MARKERS_UG):
        return "ug/m3"
    if "\u043c/\u0441" in t:
        return "m/s"
    if "\u0433\u0440\u0430\u0434" in t:
        return "deg"
    if "ppm" in t:
        return "ppm"
    if "ppb" in t:
        return "ppb"
    if "\u00b0c" in t or "\u00b0\u0441" in t:
        return "C"
    return None


def extract_unit_from_header(text: str) -> Optional[str]:
    if not text:
        return None
    unit = normalize_unit(text)
    if unit:
        return unit
    if "," in text:
        tail = text.split(",")[-1].strip()
        return normalize_unit(tail)
    return None


def find_header_row(raw: pd.DataFrame) -> Optional[int]:
    for idx, row in raw.iterrows():
        cells = [normalize_cell(val) for val in row.tolist()]
        for marker in DATE_MARKERS:
            if any(marker in cell for cell in cells):
                return int(idx)
    return None


def row_has_text(row: pd.Series) -> bool:
    for val in row.tolist():
        if isinstance(val, str) and val.strip():
            return True
    return False


def is_unit_row(row: pd.Series) -> bool:
    values = [normalize_cell(val) for val in row.tolist()]
    non_empty = [v for v in values if v]
    if not non_empty:
        return False
    unit_like = [v for v in non_empty if looks_like_unit(v)]
    return len(unit_like) >= max(1, int(len(non_empty) * 0.5))


def detect_header_rows(
    raw: pd.DataFrame,
) -> Tuple[Optional[int], Optional[int], Optional[int]]:
    header_row = find_header_row(raw)
    if header_row is None:
        return None, None, None

    subheader_row = None
    unit_row = None

    next_row_idx = header_row + 1
    if next_row_idx < len(raw):
        row_a = raw.iloc[next_row_idx]
        if row_has_text(row_a):
            if is_unit_row(row_a):
                unit_row = next_row_idx
            else:
                subheader_row = next_row_idx
                row_b_idx = header_row + 2
                if row_b_idx < len(raw):
                    row_b = raw.iloc[row_b_idx]
                    if is_unit_row(row_b):
                        unit_row = row_b_idx
        else:
            row_b_idx = header_row + 2
            if row_b_idx < len(raw):
                row_b = raw.iloc[row_b_idx]
                if is_unit_row(row_b):
                    unit_row = row_b_idx

    return header_row, subheader_row, unit_row


def make_unique(columns: List[Optional[str]]) -> List[Optional[str]]:
    counts: Dict[str, int] = {}
    result: List[Optional[str]] = []
    for col in columns:
        if col is None:
            result.append(None)
            continue
        base = col
        if base in counts:
            counts[base] += 1
            result.append(f"{base}__{counts[base]}")
        else:
            counts[base] = 0
            result.append(base)
    return result


def build_columns_and_groups(
    raw: pd.DataFrame, header_row: int, subheader_row: Optional[int]
) -> Tuple[List[Optional[str]], List[Optional[str]]]:
    header_cells = list(raw.iloc[header_row])
    group_headers: List[Optional[str]] = []
    current: Optional[str] = None
    for val in header_cells:
        if not is_blank(val):
            current = str(val).strip()
        group_headers.append(current)

    if subheader_row is not None:
        sub_cells = list(raw.iloc[subheader_row])
    else:
        sub_cells = [None] * len(header_cells)

    columns: List[Optional[str]] = []
    for head, sub in zip(header_cells, sub_cells):
        if not is_blank(sub):
            columns.append(str(sub).strip())
        elif not is_blank(head):
            columns.append(str(head).strip())
        else:
            columns.append(None)

    columns = make_unique(columns)
    return columns, group_headers


def build_units(
    raw: pd.DataFrame,
    columns: List[Optional[str]],
    group_headers: List[Optional[str]],
    unit_row: Optional[int],
) -> Dict[str, Optional[str]]:
    units: List[Optional[str]] = [None] * len(columns)
    if unit_row is not None and unit_row < len(raw):
        row = raw.iloc[unit_row]
        for i, val in enumerate(row.tolist()):
            if not is_blank(val):
                units[i] = normalize_unit(str(val).strip()) or str(val).strip()

    for i, col in enumerate(columns):
        if col is None or units[i] is not None:
            continue
        header_unit = extract_unit_from_header(group_headers[i] or "")
        if header_unit:
            units[i] = header_unit
            continue
        col_unit = extract_unit_from_header(col)
        if col_unit:
            units[i] = col_unit

    return {columns[i]: units[i] for i in range(len(columns)) if columns[i]}


def find_date_column(columns: Iterable[str]) -> Optional[str]:
    for col in columns:
        norm = normalize_cell(col)
        for marker in DATE_MARKERS:
            if marker in norm:
                return col
    return None


def clean_parameter_name(name: str) -> str:
    if not name:
        return name
    parts = [p.strip() for p in name.split(",")]
    if len(parts) > 1 and normalize_unit(parts[-1]):
        return ",".join(parts[:-1]).strip()
    return name.strip()


def normalize_raw_value(value: object) -> Optional[object]:
    if pd.isna(value):
        return None
    if isinstance(value, str):
        s = value.strip()
        if s.lower() in PLACEHOLDER_STRINGS:
            return None
        return s
    return value


def clean_city(value: Optional[str]) -> Optional[str]:
    if not value:
        return value
    s = value.strip()
    s = re.sub(r"\+\s*$", "", s).strip()
    s = re.split(r"[\(,]", s, maxsplit=1)[0].strip()
    s = re.split(
        r"(?:\b\u0443\u043b\.?\b|\b\u043f\u0440\.?\b|\b\u043f\u0440\u043e\u0441\u043f(?:\u0435\u043a\u0442)?\b)",
        s,
        maxsplit=1,
        flags=re.IGNORECASE,
    )[0].strip()
    s = re.split(
        r"(?:\b\u041f\u041d\u0417\b|\b\u0422\u0417\u0410\b|\bpost\b|\b\u043f\u043e\u0441\u0442\b|\u2116)",
        s,
        maxsplit=1,
        flags=re.IGNORECASE,
    )[0].strip()
    s = MONTH_WORDS_RE.sub("", s).strip()
    s = GENERIC_PLACE_RE.sub("", s).strip()
    s = re.split(r"(?:\u043f\u043e\u0441\u0442|post|\u2116)", s, maxsplit=1, flags=re.IGNORECASE)[0]
    s = re.sub(r"\s+\d+$", "", s).strip()
    low = re.sub(r"[\s\-.]", "", s.lower())
    if low in {"ука", "укам", "устькаменогорск"}:
        return "\u0423\u0441\u0442\u044c-\u041a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a"
    if low == "ауэзов":
        return "\u0410\u0443\u044d\u0437\u043e\u0432\u043e"
    if low == "ауэзова":
        return "\u0410\u0443\u044d\u0437\u043e\u0432\u043e"
    if low == "лубокое":
        return "\u0413\u043b\u0443\u0431\u043e\u043a\u043e\u0435"
    return s or value


def normalize_text_for_match(value: object) -> str:
    if value is None:
        return ""
    text = str(value).lower().replace("\u0451", "\u0435")
    text = text.translate(str.maketrans("aepcyxktmobh", "\u0430\u0435\u0440\u0441\u0443\u0445\u043a\u0442\u043c\u043e\u0432\u043d"))
    text = text.replace("\\", " ")
    text = re.sub(r"\s+", " ", text)
    return text.strip()


def infer_city_hint(value: object) -> Optional[str]:
    text = normalize_text_for_match(value)
    if not text:
        return None
    for token, city in CITY_HINTS:
        if token in text:
            return city
    return None


def looks_like_address(value: object) -> bool:
    text = normalize_text_for_match(value)
    if not text:
        return False
    if text.startswith("("):
        return True
    if any(marker in text for marker in ADDRESS_MARKERS):
        return True
    if re.search(r"\d", text) and ("," in text or "." in text):
        return True
    return False


def strip_station_noise(value: str) -> str:
    s = value.strip()
    s = re.sub(r"^\s*\d+\s*[\.\-]?\s*", "", s)
    s = re.sub(
        r"^\s*(?:\u0434\u0430\u043d\u043d\u044b\u0435\s+\u0437\u0430|"
        r"\u0444\u0430\u043a\u0442\u0438\u0447\u0435\u0441\u043a\u0438\u0435\s+\u0434\u0430\u043d\u043d\u044b\u0435\s+\u0437\u0430)\s+",
        "",
        s,
        flags=re.IGNORECASE,
    )
    s = re.sub(
        r"^\s*(?:\u044f\u043d\u0432\u0430\u0440\u044c|\u0444\u0435\u0432\u0440\u0430\u043b\u044c|"
        r"\u043c\u0430\u0440\u0442|\u0430\u043f\u0440\u0435\u043b\u044c|\u043c\u0430\u0439|"
        r"\u0438\u044e\u043d\u044c|\u0438\u044e\u043b\u044c|\u0430\u0432\u0433\u0443\u0441\u0442|"
        r"\u0441\u0435\u043d\u0442\u044f\u0431\u0440\u044c|\u043e\u043a\u0442\u044f\u0431\u0440\u044c|"
        r"\u043d\u043e\u044f\u0431\u0440\u044c|\u0434\u0435\u043a\u0430\u0431\u0440\u044c)\s+",
        "",
        s,
        flags=re.IGNORECASE,
    )
    if re.fullmatch(r"\d{4}", s):
        return ""
    return s.strip(" ,.-")


def normalize_station_code(value: object) -> Optional[str]:
    if is_blank(value):
        return None
    text = str(value).strip()
    if not text:
        return None

    match = STATION_CODE_RE.search(text)
    if match:
        digits = re.search(r"\d+", match.group(0))
        if digits:
            return f"\u041f\u041d\u0417-{digits.group(0)}"

    match = TZA_CODE_RE.search(text)
    if match:
        digits = re.search(r"\d+", match.group(0))
        if digits:
            return f"\u0422\u0417\u0410-{digits.group(0)}"

    match = POST_NUM_RE.search(text)
    if match:
        return f"POST-{match.group(1)}"

    match = STATION_NUM_RE.search(text)
    if match:
        digits = re.search(r"\d+", match.group(0))
        if digits:
            return f"\u041f\u041d\u0417-{digits.group(0)}"

    if re.fullmatch(r"\d+", text):
        return f"\u041f\u041d\u0417-{text}"

    return None


def is_meaningful_place(value: Optional[str]) -> bool:
    if not value:
        return False
    text = clean_city(value) or ""
    low = text.lower().strip()
    if not low:
        return False
    if looks_like_address(value):
        return False
    if not re.search(r"[a-zA-Z\u0430-\u044f\u0410-\u042f]", low):
        return False
    if re.fullmatch(r"(?:\u043f\u043d\u0437|\u0442\u0437\u0430|post)", low):
        return False
    if GENERIC_PLACE_RE.match(low):
        return False
    if MONTH_WORDS_RE.match(low):
        return False
    if low in {"\u0443\u043b", "\u043f\u0440", "\u0433", "\u043f"}:
        return False
    return True


def extract_city_from_text(value: object) -> Optional[str]:
    if is_blank(value):
        return None
    text = str(value).strip()
    if not text:
        return None

    hint = infer_city_hint(text)
    if hint:
        return hint

    match = CITY_RE.search(text)
    if match:
        return clean_city(match.group(1).strip())

    text = re.sub(r"^(?:\u0433|\u043f)\.?\s*", "", text, flags=re.IGNORECASE)
    text = re.split(r"[\(,;/]", text, maxsplit=1)[0].strip()
    if not text:
        return None
    text = clean_city(text)
    if not is_meaningful_place(text):
        return None
    return text


def canonicalize_station_identity(
    station: str,
    station_code: Optional[str],
    city: Optional[str],
    file_path: Path,
    sheet_name: str,
) -> Tuple[str, Optional[str], Optional[str]]:
    station = (station or "").strip()
    station_code = normalize_station_code(station_code) if station_code else None
    if station_code is None:
        station_code = normalize_station_code(station)

    city = clean_city(city) if city else city
    inferred_city = infer_city_hint(" | ".join([station, sheet_name, str(file_path), city or ""]))
    if city is None or looks_like_address(city) or not is_meaningful_place(city):
        city = inferred_city or city
    elif (
        inferred_city
        and normalize_text_for_match(city) != normalize_text_for_match(inferred_city)
        and (
            re.search(r"\d", city)
            or re.search(
                r"\u043d\u0430\u0439\u043c\u0430\u043d\u0431\u0430\u0435\u0432\u0430|"
                r"\u0440\u044b\u0441\u043a\u0443\u043b\u043e\u0432\u0430|"
                r"\u0434\u0435\u043a\u043e\u0440\u0430\u0442\u0438\u0432|"
                r"343 \u043a\u0432\u0430\u0440\u0442\u0430\u043b|"
                r"\u0441\u0435\u043c\u0438\u043f\u0430\u043b\u0430\u0442\u0438\u043d|"
                r"\u043a\u043b\u0438\u043d\u043a\u0430|"
                r"\u043e\u0441\u0442\u0440\u043e\u0432\u0441\u043a|"
                r"\u0441\u0435\u0440\u0438\u043a\u0431\u0430\u0435\u0432\u0430|"
                r"\u043b\u044c\u0432\u0430 \u0442\u043e\u043b\u0441\u0442\u043e\u0433\u043e|"
                r"\u0440\u0430\u0431\u043e\u0447\u0430\u044f|"
                r"\u0448\u0438\u0440\u043e\u043a\u0430\u044f|"
                r"\u043a\u0430\u0439\u0441\u0435\u043d\u043e\u0432\u0430|"
                r"\u043d\u0430\u0437\u0430\u0440\u0431\u0430\u0435\u0432\u0430|"
                r"\u0442\u044b\u043d\u044b\u0448\u043f\u0430\u0435\u0432|"
                r"\u0435\u0433\u043e\u0440\u043e\u0432\u0430|"
                r"\u0443\u0442\u0435\u043f\u043e\u0432\u0430|"
                r"\u0430\u0431\u0430\u044f|"
                r"\u043f\u043e\u043f\u043e\u0432\u0438\u0447\u0430|"
                r"\u0430\u0441\u0442\u0430\u043d\u0430|"
                r"\u0441\u0430\u0434\u0443\u0430\u043a\u0430\u0441\u043e\u0432\u0430|"
                r"\u043c\u0438\u0440\u0430",
                normalize_text_for_match(city),
            )
        )
    ):
        city = inferred_city

    if (city is None or not is_meaningful_place(city)) and station:
        station_wo_code = STATION_CODE_RE.sub("", station)
        station_wo_code = TZA_CODE_RE.sub("", station_wo_code)
        station_wo_code = STATION_NUM_RE.sub("", station_wo_code)
        station_wo_code = re.sub(
            r"(?:\u043f\u043e\u0441\u0442|post)\s*\d+",
            "",
            station_wo_code,
            flags=re.IGNORECASE,
        )
        station_wo_code = re.sub(
            r"^(?:\u0433|\u043f)\.?\s*",
            "",
            station_wo_code,
            flags=re.IGNORECASE,
        )
        candidate_city = clean_city(station_wo_code.strip(" ,.-"))
        if is_meaningful_place(candidate_city):
            city = candidate_city

    if (city is None or not is_meaningful_place(city)) and inferred_city:
        city = inferred_city

    return station, station_code, city


def find_meta_value(
    raw: pd.DataFrame,
    start_row: int,
    end_row: int,
    key_patterns: List[str],
) -> Optional[str]:
    max_row, max_col = raw.shape
    end_row = min(end_row, max_row)

    for r in range(start_row, end_row):
        row = raw.iloc[r].tolist()
        for c, cell in enumerate(row):
            key = normalize_cell(cell)
            if not key or not any(pattern in key for pattern in key_patterns):
                continue

            # Prefer values located below the header cell, then nearby cells to the right.
            candidates = []
            for dr in range(1, 4):
                candidates.append((r + dr, c))
            for dr in range(1, 3):
                for dc in range(1, 3):
                    candidates.append((r + dr, c + dc))
            for dc in range(1, 4):
                candidates.append((r, c + dc))

            for rr, cc in candidates:
                if rr >= end_row or rr < 0 or cc >= max_col or cc < 0:
                    continue
                val = raw.iat[rr, cc]
                if is_blank(val):
                    continue
                val_norm = normalize_cell(val)
                if not val_norm:
                    continue
                if any(pattern in val_norm for pattern in key_patterns):
                    continue
                return str(val).strip()

    return None


def infer_city_from_context(
    file_path: Path,
    sheet_name: str,
    station_code: Optional[str],
    station: Optional[str] = None,
    meta_city: Optional[str] = None,
    meta_address: Optional[str] = None,
) -> Optional[str]:
    for candidate in (meta_city, meta_address, station, sheet_name, str(file_path)):
        city = infer_city_hint(candidate)
        if city:
            return city

    if station_code:
        path_text = normalize_text_for_match(file_path)
        sheet_text = normalize_text_for_match(sheet_name)
        code_only_sheet = bool(
            re.fullmatch(r"\d+", sheet_text)
            or re.fullmatch(r"\u043f\u043d\u0437\s*\d+", sheet_text)
        )

        if "\u0432\u043a\u043e \u0430\u0432\u0442\u043e\u043c\u0430\u0442\u0438\u043a\u0430 2023" in path_text and code_only_sheet:
            return "\u0423\u0441\u0442\u044c-\u041a\u0430\u043c\u0435\u043d\u043e\u0433\u043e\u0440\u0441\u043a"

    return None


def infer_station_code_from_context(
    file_path: Path, sheet_name: str, station: str, city: Optional[str]
) -> Optional[str]:
    path_text = str(file_path).lower()
    sheet_text = sheet_name.strip().lower()
    city_text = (city or "").lower()
    station_text = (station or "").lower()
    if not city_text:
        inferred_city = extract_city_from_text(station)
        city_text = (inferred_city or "").lower()
    automation_context = any(
        token in path_text
        for token in [
            "\u0430\u0432\u0442\u043e\u043c\u0430\u0442\u0438\u043a",
            "\u0432\u043a\u043e \u0437\u0430\u0432",
            "\u0432\u043a\u043e_\u0438\u0441\u0445\u043e\u0434\u043d\u0438\u043a\u0438_\u0430\u0432\u0442\u043e\u043c\u0430\u0442\u0438\u043a\u0430",
        ]
    )

    if not automation_context:
        return None

    if city_text == "\u0430\u043b\u0442\u0430\u0439":
        return "\u041f\u041d\u0417-1"
    if city_text == "\u0433\u043b\u0443\u0431\u043e\u043a\u043e\u0435":
        return "\u041f\u041d\u0417-2"
    if city_text == "\u0448\u0435\u043c\u043e\u043d\u0430\u0438\u0445\u0430":
        return "\u041f\u041d\u0417-1"
    if city_text == "\u0440\u0438\u0434\u0434\u0435\u0440" and (
        re.search(r"(?:^|\s)6(?:$|\s)", sheet_text)
        or re.search(r"(?:^|\s)6(?:$|\s)", station_text)
    ):
        return "\u041f\u041d\u0417-6"

    return None


def is_generic_sheet_name(value: Optional[str]) -> bool:
    if not value:
        return True
    s = value.strip()
    if not s:
        return True
    return bool(GENERIC_SHEET_RE.match(s))


def parse_station_info(
    sheet_name: str, file_path: Path
) -> Tuple[str, Optional[str], Optional[str]]:
    station = sheet_name.strip() if sheet_name else ""
    if is_generic_sheet_name(station):
        station = file_path.stem
    station = strip_station_noise(station)

    station_code = None
    for pattern in (STATION_CODE_RE, TZA_CODE_RE, POST_NUM_RE, STATION_NUM_RE):
        match = pattern.search(station)
        if match:
            station_code = normalize_station_code(match.group(0))
            if station_code:
                break

    if station_code is None and re.fullmatch(r"\d+", station):
        station_code = normalize_station_code(station)

    city = None
    match = CITY_RE.search(station)
    if match:
        city = clean_city(match.group(1).strip())
    elif station_code and station:
        station_wo_code = STATION_CODE_RE.sub("", station)
        station_wo_code = TZA_CODE_RE.sub("", station_wo_code)
        station_wo_code = STATION_NUM_RE.sub("", station_wo_code)
        station_wo_code = re.sub(
            r"(?:\u043f\u043e\u0441\u0442|post)\s*\d+",
            "",
            station_wo_code,
            flags=re.IGNORECASE,
        )
        station_wo_code = re.sub(
            r"^(?:\u0433|\u043f)\.?\s*",
            "",
            station_wo_code,
            flags=re.IGNORECASE,
        )
        candidate_city = clean_city(station_wo_code.strip(" ,.-"))
        if is_meaningful_place(candidate_city):
            city = candidate_city

    return station, station_code, city


def parse_station_from_sheet(
    raw: pd.DataFrame,
    header_row: int,
    sheet_name: str,
    file_path: Path,
) -> Tuple[str, Optional[str], Optional[str]]:
    station, station_code, city = parse_station_info(sheet_name, file_path)
    fallback_station, fallback_code, fallback_city = parse_station_info("", file_path)

    start_row = max(0, header_row - 25)
    if station_code is None and re.fullmatch(r"\d+", sheet_name.strip()):
        station_code = normalize_station_code(sheet_name.strip())
    meta_station_code = find_meta_value(raw, start_row, header_row, META_STATION_CODE_KEYS)
    meta_city = find_meta_value(raw, start_row, header_row, META_CITY_KEYS)
    meta_address = find_meta_value(raw, start_row, header_row, META_ADDRESS_KEYS)

    if station_code is None and meta_station_code:
        station_code = normalize_station_code(meta_station_code)
    if city is None and meta_city:
        city = extract_city_from_text(meta_city)
    if city is None and meta_address:
        city = extract_city_from_text(meta_address)

    for i in range(start_row, header_row):
        row = raw.iloc[i].tolist()
        if not row:
            continue
        key = normalize_cell(row[0]) if len(row) > 0 else ""
        val = row[1] if len(row) > 1 else None

        if META_POST in key and station_code is None and not is_blank(val):
            station_code = normalize_station_code(f"POST-{str(val).strip()}") or f"POST-{str(val).strip()}"

        if META_CITY in key and city is None and not is_blank(val):
            city = extract_city_from_text(val)

        if isinstance(row[0], str):
            text = row[0].strip()
            match = (
                STATION_CODE_RE.search(text)
                or TZA_CODE_RE.search(text)
                or POST_NUM_RE.search(text)
                or STATION_NUM_RE.search(text)
            )
            if match and station_code is None:
                station_code = normalize_station_code(match.group(0))

    if station_code is None:
        for i in range(start_row, header_row):
            for cell in raw.iloc[i].tolist():
                if isinstance(cell, str):
                    text = cell.strip()
                    match = (
                        STATION_CODE_RE.search(text)
                        or TZA_CODE_RE.search(text)
                        or POST_NUM_RE.search(text)
                    )
                    if match:
                        station_code = normalize_station_code(match.group(0))
                        break
            if station_code:
                break

    if is_generic_sheet_name(station):
        station = fallback_station
    if station_code is None and fallback_code is not None:
        station_code = fallback_code
    if city is None and fallback_city is not None:
        city = fallback_city
    if city is None or looks_like_address(city):
        inferred_city = infer_city_from_context(
            file_path,
            sheet_name,
            station_code,
            station=station,
            meta_city=meta_city,
            meta_address=meta_address,
        )
        if inferred_city:
            city = inferred_city
    if station_code is None:
        station_code = infer_station_code_from_context(file_path, sheet_name, station, city)
    if city is None or looks_like_address(city):
        inferred_city = extract_city_from_text(station)
        if inferred_city:
            city = inferred_city
    if not station and station_code:
        station = station_code

    if city and station_code:
        station = f"{city} {station_code}"
    elif station_code and station and station_code not in station:
        station = f"{station} {station_code}"

    return station, station_code, city


def parse_sheet(
    raw: pd.DataFrame,
    sheet_name: str,
    file_path: Path,
) -> Tuple[pd.DataFrame, str, List[str], Dict[str, Optional[str]], str, Optional[str], Optional[str]]:
    header_row, subheader_row, unit_row = detect_header_rows(raw)
    if header_row is None:
        raise ValueError("header row not found")

    columns, group_headers = build_columns_and_groups(raw, header_row, subheader_row)
    units_by_col = build_units(raw, columns, group_headers, unit_row)

    start_row = max(r for r in [header_row, subheader_row, unit_row] if r is not None) + 1
    df = raw.iloc[start_row:].copy()
    df.columns = columns

    keep_cols = [
        c for c in df.columns if c and not str(c).strip().lower().startswith("unnamed")
    ]
    df = df[keep_cols]

    date_col = find_date_column(df.columns)
    if date_col is None:
        raise ValueError("date column not found")

    df[date_col] = pd.to_datetime(df[date_col], errors="coerce", dayfirst=True)
    df = df[df[date_col].notna()]

    value_cols = [c for c in df.columns if c != date_col and df[c].notna().any()]

    station, station_code, city = parse_station_from_sheet(
        raw, header_row, sheet_name, file_path
    )
    return df, date_col, value_cols, units_by_col, station, station_code, city


def iter_measurements(
    df: pd.DataFrame,
    date_col: str,
    value_cols: List[str],
    units_by_col: Dict[str, Optional[str]],
    station: str,
    station_code: Optional[str],
    city: Optional[str],
    sheet_name: str,
    source_file_id: int,
) -> Iterator[Dict[str, object]]:
    for col in value_cols:
        series = df[col].map(normalize_raw_value)
        mask = series.notna()
        if not mask.any():
            continue
        ts = df.loc[mask, date_col]
        values = series.loc[mask]
        value_str = values.astype(str).str.strip()
        value_num = pd.to_numeric(
            value_str.str.replace(",", ".", regex=False), errors="coerce"
        )

        for idx, ts_val, raw_val, num_val in zip(
            values.index, ts.values, value_str.values, value_num.values
        ):
            if raw_val is None:
                continue
            try:
                ts_val = pd.Timestamp(ts_val).to_pydatetime()
            except Exception:  # noqa: BLE001
                pass
            if pd.isna(num_val):
                value_num_out = None
                value_text_out = str(raw_val)
            else:
                value_num_out = float(num_val)
                value_text_out = None

            yield {
                "ts": ts_val,
                "station": station,
                "station_code": station_code,
                "city": city,
                "parameter": clean_parameter_name(col),
                "parameter_raw": str(col),
                "value_num": value_num_out,
                "value_text": value_text_out,
                "unit": units_by_col.get(col),
                "source_file_id": source_file_id,
                "sheet": sheet_name,
                "row_num": int(idx),
            }


def open_excel(path: Path) -> pd.ExcelFile:
    suffix = path.suffix.lower()
    if suffix == ".xlsx":
        return pd.ExcelFile(path, engine="openpyxl")
    if suffix == ".xls":
        return pd.ExcelFile(path, engine="xlrd")
    raise ValueError(f"unsupported file type: {suffix}")


def iter_excel_files(root: Path) -> Iterator[Path]:
    for path in root.rglob("*"):
        if path.is_dir():
            continue
        if path.name.startswith("~$"):
            continue
        if path.suffix.lower() in {".xlsx", ".xls"}:
            yield path


def chunked(iterable: Iterable[Dict[str, object]], size: int) -> Iterator[List[Dict[str, object]]]:
    batch: List[Dict[str, object]] = []
    for item in iterable:
        batch.append(item)
        if len(batch) >= size:
            yield batch
            batch = []
    if batch:
        yield batch


def get_engine(db_url: str):
    try:
        return create_engine(db_url, future=True)
    except TypeError:
        return create_engine(db_url)


def define_schema(metadata: MetaData):
    source_files = Table(
        "source_files",
        metadata,
        Column("id", Integer, primary_key=True),
        Column("path", Text, nullable=False, unique=True),
        Column("size", Integer, nullable=False),
        Column("mtime", Float, nullable=False),
        Column("imported_at", DateTime, nullable=False),
    )
    measurements = Table(
        "measurements",
        metadata,
        Column("id", Integer, primary_key=True),
        Column("ts", DateTime, nullable=False),
        Column("station", Text, nullable=False),
        Column("station_code", String(32)),
        Column("city", Text),
        Column("parameter", Text, nullable=False),
        Column("parameter_raw", Text),
        Column("value_num", Float),
        Column("value_text", Text),
        Column("unit", String(32)),
        Column("source_file_id", Integer, nullable=False),
        Column("sheet", Text),
        Column("row_num", Integer),
    )
    Index("idx_measurements_ts", measurements.c.ts)
    Index("idx_measurements_station", measurements.c.station)
    Index("idx_measurements_station_code", measurements.c.station_code)
    Index("idx_measurements_param", measurements.c.parameter)
    Index("idx_measurements_city", measurements.c.city)
    return source_files, measurements


def init_db(engine) -> Tuple[Table, Table]:
    metadata = MetaData()
    source_files, measurements = define_schema(metadata)
    metadata.create_all(engine)
    return source_files, measurements


def get_or_prepare_source(
    conn,
    source_files: Table,
    measurements: Table,
    path: Path,
    force: bool,
) -> Tuple[int, bool]:
    stat = path.stat()
    row = conn.execute(
        text("SELECT id, size, mtime FROM source_files WHERE path = :path"),
        {"path": str(path)},
    ).mappings().first()
    if row:
        if not force and row["size"] == stat.st_size and row["mtime"] == stat.st_mtime:
            return int(row["id"]), True
        conn.execute(
            text("DELETE FROM measurements WHERE source_file_id = :sid"),
            {"sid": row["id"]},
        )
        conn.execute(
            text(
                "UPDATE source_files SET size = :size, mtime = :mtime, imported_at = :ts WHERE id = :sid"
            ),
            {
                "size": stat.st_size,
                "mtime": stat.st_mtime,
                "ts": datetime.now(timezone.utc),
                "sid": row["id"],
            },
        )
        return int(row["id"]), False

    result = conn.execute(
        source_files.insert().values(
            path=str(path),
            size=stat.st_size,
            mtime=stat.st_mtime,
            imported_at=datetime.now(timezone.utc),
        )
    )
    source_id = result.inserted_primary_key[0]
    return int(source_id), False


def import_file(
    engine,
    source_files: Table,
    measurements: Table,
    path: Path,
    force: bool,
    batch_size: int,
) -> int:
    with engine.begin() as conn:
        source_id, skip = get_or_prepare_source(
            conn, source_files, measurements, path, force
        )
        if skip:
            print(f"skip {path}")
            return 0

        try:
            xl = open_excel(path)
        except Exception as exc:  # noqa: BLE001
            print(f"failed to open {path}: {exc}")
            return 0

        inserted = 0
        for sheet_name in xl.sheet_names:
            try:
                raw = xl.parse(sheet_name=sheet_name, header=None)
                df, date_col, value_cols, units_by_col, station, station_code, city = parse_sheet(
                    raw, sheet_name, path
                )
            except Exception as exc:  # noqa: BLE001
                print(f"skip sheet {path}::{sheet_name}: {exc}")
                continue

            record_iter = iter_measurements(
                df,
                date_col,
                value_cols,
                units_by_col,
                station,
                station_code,
                city,
                sheet_name,
                source_id,
            )
            for batch in chunked(record_iter, batch_size):
                conn.execute(measurements.insert(), batch)
                inserted += len(batch)

        print(f"imported {inserted} rows from {path}")
        return inserted


def cmd_init(args) -> None:
    engine = get_engine(args.db)
    init_db(engine)
    print("db initialized")


def cmd_import(args) -> None:
    engine = get_engine(args.db)
    source_files, measurements = init_db(engine)

    root = Path(args.root)
    files = list(iter_excel_files(root))
    if args.pattern:
        files = [p for p in files if args.pattern.lower() in p.as_posix().lower()]
    if args.limit:
        files = files[: args.limit]

    total = 0
    for path in files:
        total += import_file(
            engine, source_files, measurements, path, args.force, args.batch_size
        )
    print(f"total inserted: {total}")


def cmd_stats(args) -> None:
    engine = get_engine(args.db)
    with engine.connect() as conn:
        total = conn.execute(text("SELECT COUNT(*) FROM measurements")).scalar()
        bounds = conn.execute(
            text("SELECT MIN(ts) AS min_ts, MAX(ts) AS max_ts FROM measurements")
        ).mappings().first()
        print(f"measurements: {total}")
        if bounds:
            print(f"range: {bounds['min_ts']} .. {bounds['max_ts']}")
        top_params = conn.execute(
            text(
                "SELECT parameter, COUNT(*) AS c FROM measurements GROUP BY parameter ORDER BY c DESC LIMIT 10"
            )
        ).mappings().all()
        if top_params:
            print("top parameters:")
            for row in top_params:
                print(f"  {row['parameter']}: {row['c']}")


def cmd_query(args) -> None:
    engine = get_engine(args.db)
    sql = (
        "SELECT ts, station, parameter, value_num, value_text, unit "
        "FROM measurements WHERE 1=1"
    )
    params: Dict[str, object] = {}
    if args.start:
        params["start"] = datetime.fromisoformat(args.start)
        sql += " AND ts >= :start"
    if args.end:
        params["end"] = datetime.fromisoformat(args.end)
        sql += " AND ts <= :end"
    if args.station:
        params["station"] = f"%{args.station.lower()}%"
        sql += " AND LOWER(station) LIKE :station"
    if args.parameter:
        params["parameter"] = f"%{args.parameter.lower()}%"
        sql += " AND LOWER(parameter) LIKE :parameter"
    sql += " ORDER BY ts ASC"
    if args.limit:
        sql += " LIMIT :limit"
        params["limit"] = args.limit

    with engine.connect() as conn:
        rows = conn.execute(text(sql), params).fetchall()

    if args.out:
        import csv

        with open(args.out, "w", newline="", encoding="utf-8") as f:
            writer = csv.writer(f)
            writer.writerow(["ts", "station", "parameter", "value_num", "value_text", "unit"])
            for row in rows:
                writer.writerow(row)
        print(f"wrote {len(rows)} rows to {args.out}")
    else:
        print(f"rows: {len(rows)}")
        for row in rows[:10]:
            print(row)


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Import Excel files into a database for period/parameter queries."
    )
    parser.add_argument(
        "--db",
        default=os.getenv("ECO_DB_URL", "sqlite:///eco.db"),
        help="Database URL (default: sqlite:///eco.db or ECO_DB_URL).",
    )
    sub = parser.add_subparsers(dest="command", required=True)

    p_init = sub.add_parser("init", help="Initialize database schema.")
    p_init.set_defaults(func=cmd_init)

    p_import = sub.add_parser("import", help="Import Excel files from a folder.")
    p_import.add_argument("--root", default=".", help="Root folder to scan.")
    p_import.add_argument("--pattern", help="Only import files with substring in path.")
    p_import.add_argument("--limit", type=int, help="Limit number of files.")
    p_import.add_argument("--force", action="store_true", help="Re-import even if unchanged.")
    p_import.add_argument("--batch-size", type=int, default=1000, help="Insert batch size.")
    p_import.set_defaults(func=cmd_import)

    p_stats = sub.add_parser("stats", help="Show basic database stats.")
    p_stats.set_defaults(func=cmd_stats)

    p_query = sub.add_parser("query", help="Query by date/parameter/station.")
    p_query.add_argument("--start", help="Start datetime (ISO, e.g. 2024-01-01).")
    p_query.add_argument("--end", help="End datetime (ISO, e.g. 2024-01-31T23:59).")
    p_query.add_argument("--station", help="Station name filter (substring).")
    p_query.add_argument("--parameter", help="Parameter name filter (substring).")
    p_query.add_argument("--limit", type=int, default=1000, help="Limit rows.")
    p_query.add_argument("--out", help="Write CSV to this path.")
    p_query.set_defaults(func=cmd_query)

    return parser


def main() -> None:
    parser = build_parser()
    args = parser.parse_args()
    args.func(args)


if __name__ == "__main__":
    main()

