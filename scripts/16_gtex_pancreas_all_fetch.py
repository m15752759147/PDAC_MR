#!/usr/bin/env python3
"""
Remote BGZF region extraction for eQTL Catalogue full summary statistics
(QTD000266.all.tsv.gz, GRCh38, tabix-sorted by chromosome/position).

Uses HTTP Range requests + binary search over compressed byte offsets, so only
a few MB are transferred instead of the full 2.9 GB file. No pysam/tabix CLI
required; stdlib only.

Usage:
  python 16_gtex_pancreas_all_fetch.py --chrom 5 --start 1100000 --end 1650000 \
      --url https://ftp.ebi.ac.uk/pub/databases/spot/eQTL/sumstats/QTS000015/QTD000266/QTD000266.all.tsv.gz \
      --out data/processed/gtex_pancreas_QTD000266_all_5p1533.tsv
"""
import argparse
import gzip
import struct
import sys
import os
import time
import urllib.request

BGZF_MAGIC = b"\x1f\x8b\x08\x04"


def fetch_range(url, start, end, retries=5):
    size = end - start + 1
    for attempt in range(retries):
        try:
            req = urllib.request.Request(url, headers={"Range": f"bytes={start}-{end}"})
            with urllib.request.urlopen(req, timeout=90) as resp:
                data = resp.read()
            if len(data) == size:
                return data
        except Exception as exc:
            if attempt == retries - 1:
                raise
            sys.stderr.write(f"  retry {attempt + 1} at {start}-{end}: {exc}\n")
            time.sleep(1 + attempt)
    raise IOError(f"Failed to fetch {start}-{end}")


def file_size(url):
    req = urllib.request.Request(url, method="HEAD")
    with urllib.request.urlopen(req, timeout=60) as resp:
        return int(resp.headers["Content-Length"])


def iter_bgzf_blocks(buf, base=0):
    """Yield (absolute_start, absolute_end, decompressed_bytes) for complete BGZF blocks."""
    i = 0
    n = len(buf)
    while i < n - 18:
        if buf[i:i + 4] != BGZF_MAGIC:
            i += 1
            continue
        xlen = struct.unpack_from("<H", buf, i + 10)[0]
        hdr_len = 12 + xlen
        if i + hdr_len > n:
            break
        # BGZF extra subfield: SI1='B', SI2='C', SLEN=2, BSIZE-1
        if buf[i + 12:i + 16] != b"BC\x02\x00":
            i += 1
            continue
        bsize = struct.unpack_from("<H", buf, i + 16)[0] + 1
        if bsize < hdr_len or i + bsize > n:
            break
        block = buf[i:i + bsize]
        try:
            dec = gzip.decompress(block)
        except Exception:
            i += 1
            continue
        yield (base + i, base + i + bsize, dec)
        i += bsize


def probe(url, offset, window=262144, total=None):
    """Return (first_key, last_key, n_lines, first_block_start) for a window."""
    if total is None:
        total = file_size(url)
    end = min(offset + window - 1, total - 1)
    buf = fetch_range(url, offset, end)
    lines = []
    first_abs = None
    for bs, be, dec in iter_bgzf_blocks(buf, base=offset):
        if first_abs is None:
            first_abs = bs
        lines.extend(dec.decode("utf-8", errors="replace").splitlines())
    keys = []
    for ln in lines:
        if not ln or ln.startswith("#") or ln.startswith("molecular_trait_id"):
            continue
        p = ln.split("\t")
        if len(p) < 3:
            continue
        try:
            keys.append((p[1], int(p[2])))
        except ValueError:
            continue
    if not keys:
        return None, None, 0, first_abs
    return keys[0], keys[-1], len(keys), first_abs


# eQTL Catalogue TBI names order (lexicographic, matching file sort order)
CHROM_ORDER = ["1"] + [str(i) for i in range(10, 20)] + ["2"] + \
              [str(i) for i in range(20, 23)] + [str(i) for i in range(3, 10)] + ["X", "Y", "MT"]


def chrom_rank(chrom):
    return CHROM_ORDER.index(chrom) if chrom in CHROM_ORDER else 99


def key_lt(key, target_chrom, target_pos):
    c, p = key
    rc, rt = chrom_rank(c), chrom_rank(target_chrom)
    if rc != rt:
        return rc < rt
    return p < target_pos


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--url", default="https://ftp.ebi.ac.uk/pub/databases/spot/eQTL/sumstats/QTS000015/QTD000266/QTD000266.all.tsv.gz")
    ap.add_argument("--chrom", required=True)
    ap.add_argument("--start", type=int, required=True)
    ap.add_argument("--end", type=int, required=True)
    ap.add_argument("--out", required=True)
    ap.add_argument("--window", type=int, default=262144)
    ap.add_argument("--pad", type=int, default=3000000, help="padding bytes around located start")
    ap.add_argument("--start-byte", type=int, default=None,
                    help="optional calibrated compressed byte offset (skips binary search)")
    ap.add_argument("--span-bytes", type=int, default=3000000)
    args = ap.parse_args()

    total = file_size(args.url)
    print(f"[fetch] url={args.url}", flush=True)
    print(f"[fetch] compressed size={total:,} bytes; target chr{args.chrom}:{args.start}-{args.end}", flush=True)

    if args.start_byte is None:
        # Binary search for the smallest compressed offset whose first decoded
        # record is >= (chrom, start). Records are sorted lexicographically by chrom.
        lo, hi = 0, total - 1
        for it in range(36):
            if hi - lo < args.window:
                break
            mid = (lo + hi) // 2
            first, last, n, first_abs = probe(args.url, mid, args.window, total)
            if first is None:
                lo = mid + args.window
                continue
            if key_lt(first, args.chrom, args.start):
                lo = mid + args.window
            else:
                hi = mid
            if lo > hi:
                break
        print(f"[fetch] binary search bracket: lo={lo:,}, hi={hi:,}", flush=True)
        cur = max(0, lo - args.pad)
        n_chunks = 40
        chunk_span = args.pad
    else:
        cur = max(0, args.start_byte)
        n_chunks = 8
        chunk_span = args.span_bytes
        print(f"[fetch] using calibrated byte offset {cur:,} (span {chunk_span:,})", flush=True)

    out_lines = []
    seen_header = False
    cols = None
    out_of_range = False
    n_blocks = 0
    for chunk_i in range(n_chunks):
        c_end = min(cur + chunk_span - 1, total - 1)
        buf = fetch_range(args.url, cur, c_end)
        bs_list = list(iter_bgzf_blocks(buf, base=cur))
        if not bs_list:
            break
        n_blocks += len(bs_list)
        for bs, be, dec in bs_list:
            for ln in dec.decode("utf-8", errors="replace").splitlines():
                if not ln:
                    continue
                if ln.startswith("molecular_trait_id"):
                    cols = ln.split("\t")
                    seen_header = True
                    continue
                if ln.startswith("#"):
                    continue
                p = ln.split("\t")
                # skip truncated first/last lines (BGZF blocks can split lines)
                if len(p) < 19 or not p[2].isdigit():
                    continue
                if p[1] != args.chrom:
                    if chrom_rank(p[1]) > chrom_rank(args.chrom):
                        out_of_range = True
                        break
                    continue
                pos = int(p[2])
                if pos < args.start:
                    continue
                if pos > args.end:
                    out_of_range = True
                    break
                out_lines.append(ln)
            if out_of_range:
                break
        if out_of_range:
            break
        print(f"[fetch] chunk {chunk_i}: blocks={len(bs_list)}, rows={len(out_lines)}, oor={out_of_range}", flush=True)
        # continue from the last complete block end
        nxt = bs_list[-1][1]
        if nxt <= cur:
            break
        cur = nxt

    default_cols = ["molecular_trait_id", "chromosome", "position", "ref", "alt", "variant",
                    "ma_samples", "maf", "pvalue", "beta", "se", "type", "ac", "an",
                    "r2", "molecular_trait_object_id", "gene_id", "median_tpm", "rsid"]
    os.makedirs(os.path.dirname(os.path.abspath(args.out)), exist_ok=True)
    with open(args.out, "w", encoding="utf-8") as f:
        f.write("\t".join(cols or default_cols) + "\n")
        f.write("\n".join(out_lines) + "\n")
    print(f"[fetch] wrote {len(out_lines):,} rows to {args.out} "
          f"({n_blocks} BGZF blocks, header={seen_header})", flush=True)
    if out_lines:
        positions = [int(ln.split("\t")[2]) for ln in out_lines]
        n_rsids = len(set(ln.split("\t")[18] for ln in out_lines if len(ln.split("\t")) > 18 and ln.split("\t")[18].startswith("rs")))
        print(f"[fetch] pos range {min(positions)}-{max(positions)}; "
              f"unique rsIDs={n_rsids:,}",
              flush=True)


if __name__ == "__main__":
    main()
