#!/usr/bin/env python3
"""19_build_supplement.py: Supporting Information.

Tables and figures follow one another without forced page breaks, all pages are portrait, a short table is kept whole on
one page, and the caption of a long table starts with room for its first rows.
Builds the supplement from the result tables (results/tables, results/<SRC>) and the figures, as
  - an HTML file (rendered to PDF with Chrome headless, so the layout can be checked), and
  - a .docx file with the same content (python-docx).
Tables (S1-S7) and figures (S1-S8) are numbered in the order of their first citation in the main text. Table S1 (results by
country) is a spreadsheet written by build_table_s1() and is not printed in the document. Figure S3 is split into
panels S3a-S3d (one per trajectory type) so that each country panel is legible.

Usage: python3 scripts/19_build_supplement.py <build_dir>
"""
import csv, os, re, sys, html
from PIL import Image
Image.MAX_IMAGE_PIXELS = None

HERE = os.path.dirname(os.path.abspath(__file__))
BASE = os.path.dirname(HERE)
T = os.path.join(BASE, "results", "tables")
FIG = os.path.join(BASE, "figures")
OUT = sys.argv[1] if len(sys.argv) > 1 else os.path.join(BASE, "Supplement_build")
os.makedirs(os.path.join(OUT, "img"), exist_ok=True)

TITLE = "Decoupling of Fishing Intensity from Economic Growth across 144 Countries"
AUTHORS = "Jose T. Montero, Enrico L. Rezende, Renato Gozzer-Wuest, Manuel Muñoz, Carlos Riquelme, and Enrique Alonso-Población"


# ---------------------------------------------------------------- helpers
def rd(path):
    return list(csv.DictReader(open(path, encoding="utf8")))


def fnum(x, d=2):
    try:
        v = float(x)
    except Exception:
        return "–"
    s = f"{v:.{d}f}"
    if float(s) == 0 and v != 0:      # a value that rounds to zero keeps one more decimal instead of printing "−0.00"
        s = f"{v:.{d + 1}f}"
    return s.replace("-", "−")


def fp(x):
    try:
        v = float(x)
    except Exception:
        return "–"
    if v < 0.001:
        return "<0.001"
    return f"{v:.3f}"


def money(x):
    try:
        v = float(x)
    except Exception:
        return "–"
    if v >= 1e7 or v <= 0:
        return "–"
    return f"{v:,.0f}"


def img(src, name, max_px=4200):
    """Copy a figure into the build folder, limited to 600 dpi at a 7 in print width."""
    dst = os.path.join(OUT, "img", name)
    im = Image.open(src)
    if im.size[0] > max_px:
        im = im.resize((max_px, round(im.size[1] * max_px / im.size[0])), Image.LANCZOS)
    # 256-colour palette: visually identical for these plots and keeps each file under the 10 MB limit of the publisher at 600 dpi
    im.convert("RGB").quantize(colors=256, method=Image.Quantize.MEDIANCUT, dither=Image.Dither.NONE).save(dst, dpi=(600, 600), optimize=True)
    return dst, im.size


# ---------------------------------------------------------------- content model
E = []  # list of elements


def h1(t): E.append(("h1", t))
def h2(t): E.append(("h2", t))
def p(t): E.append(("p", t))
def note(t): E.append(("note", t))
def pagebreak(): E.append(("pb",))
def landscape(on): E.append(("land", on))


def table(caption, head, rows, widths, align=None, size=8.5, notes=None):
    """rows: list of lists, or {'group': text} for a spanning sub-heading row, or {'bold': [cells]}."""
    E.append(("table", dict(caption=caption, head=head, rows=rows, widths=widths,
                            align=align or ["l"] + ["r"] * (len(head) - 1), size=size, notes=notes or [])))


def figure(files, caption, width_in=6.6):
    E.append(("fig", dict(files=files, caption=caption, width=width_in)))


# ================================================================ CONTENT
# Tables and figures are numbered in the order in which the main text first cites them.
# ---- shared data
cf = rd(os.path.join(T, "TableS_countries_FAOmar.csv"))
cs = rd(os.path.join(T, "TableS_countries_SAU.csv"))
ok = [r for r in cf if r["Status"] == "OK"]
skipped = sorted(r["Country"] for r in cf if r["Status"] != "OK")
NAME = {r["ISO3"]: r["Country"] for r in cs}
NAME.update({r["ISO3"]: r["Country"] for r in cf})
# countries whose income series is the World Bank series in current international dollars (not in the Penn World Table)
WB_INCOME = {r["iso3"] for r in rd(os.path.join(BASE, "results", "inputs", "income_source_by_country.csv")) if r["income_source"] != "PWT 10.01"}
WB_FAO = sorted(NAME[i] for i in WB_INCOME if any(r["ISO3"] == i for r in ok))
# effect of adding the FAO catches of overseas territories on the aggregated fishing intensity (script 23)
_tr = {r["group"]: r for r in rd(os.path.join(T, "TableS_territory_catch_FAO.csv"))}
assert all(r["year_of_max"] == r["year_of_max_with_territories"] for r in _tr.values())
TERR_NOTE = ("Adding the FAO catches of the territories to the sovereign state raises the aggregated fishing intensity (Figure 2 of the main text) by "
             f"{float(_tr['Global North']['increase_pct_min']):.1f}%–{float(_tr['Global North']['increase_pct_max']):.1f}% in the Global North, depending on the year (median {float(_tr['Global North']['increase_pct_median']):.1f}%), "
             f"by at most {float(_tr['Global South']['increase_pct_max']):.1f}% in the Global South, and by {float(_tr['All']['increase_pct_min']):.1f}%–{float(_tr['All']['increase_pct_max']):.1f}% for all countries, "
             "without changing the year of maximum intensity of any group. Its effect on the results by country is given in Tables S2c, S2d, and S2f.")
TRAJ = ["EKC (supported)", "EKC-shaped*", "Monotone increase", "U-shape", "Monotone decrease"]
TRAJ_TXT = {
    "EKC (supported)": "EKC supported: significant breakpoint, positive slope before and negative slope after",
    "EKC-shaped*": "EKC-shaped without statistical support: positive slope before and negative slope after",
    "Monotone increase": "Monotonic increase: positive slope before and after the estimated breakpoint",
    "U-shape": "U-shape: negative or flat slope before and positive slope after",
    "Monotone decrease": "Monotonic decrease: negative or flat slope before and after",
}
SERIES = {"FAOmar": "FAO, national fleet", "SAU": "SAU, national fleet", "SAUeez": "SAU, within EEZ (all fleets)", "SAUeezDom": "SAU, within EEZ (own fleet)"}


def n_of(grp, traj):
    return sum(1 for r in ok if r["Group_UNCTAD"] == grp and r["Trajectory"] == traj)


def names_of(grp, traj):
    return ", ".join(sorted(r["Country"] for r in ok if r["Group_UNCTAD"] == grp and r["Trajectory"] == traj)) or "–"


def countries(codes):
    """'CYP,VUT' -> 'Cyprus, Vanuatu'; empty -> 'none'."""
    cc = [c_ for c_ in codes.split(",") if c_]
    return ", ".join(sorted(NAME.get(c_, c_) for c_ in cc)) if cc else "none"


# ---- Title and guide
E.append(("title", "Supporting Information", TITLE, AUTHORS))

h1("Contents")
p("**Guide to this document** — catch series, definitions, and abbreviations.")
p("**Table S1.** Results by country of the segmented regressions for the four catch series (separate spreadsheet, file Table_S1_country_results.xlsx).")
p("**Table S2.** Sensitivity of the comparisons between the Global North and the Global South.")
p("Parts of Table S2: (a) all values, (b) extreme values removed, (c) and (d) alternative groups, catch series, and rule for extreme values, (e) frequency of EKC support, (f) agreement between catch series, (g) without the countries with World Bank income, (h) countries with nearly monotonic income, (i) declines and plateaus, (j) balanced panels of countries, (k) tests and power, (l) decline in time without a model.")
p("**Table S3.** Principal component analysis of the Worldwide Governance Indicators.")
p("**Table S4.** Second stage models of breakpoint income on governance.")
p("**Table S5.** Governance, country income, and the breakpoint: models of breakpoint income and of the occurrence of a transition, and a fisheries management index.")
p("**Table S6.** Trajectory types of the countries, and countries in each type.")
p("**Table S7.** Catch of national fleets inside and outside their own EEZ, and trade in fishery products.")
p("**Figure S1.** Phase trajectories of the countries with EKC support.")
p("**Figure S2.** Phase trajectories of the Global North countries without EKC support.")
p("**Figure S3 (a–d).** Phase trajectories of the Global South countries without EKC support, by trajectory type.")
p("**Figure S4.** Serial correlation in the country models.")
p("**Figure S5.** Phase trajectories of the 12 countries of Figure 4 with free axis scales.")
p("**Figure S6.** Diagnostics of the unweighted second stage model.")
p("**Figure S7.** Figures 2 and 3 of the main text with the Sea Around Us catches of national fleets.")
p("**Figure S8.** Figures 2 and 3 of the main text with the Sea Around Us catches taken within the EEZ.")

pagebreak()
h1("Guide to this document")
p("Unless stated otherwise, tables and figures use the primary data of the main text: the marine catches of national fleets "
  "reported to FAO (major fishing areas 18–88), divided by the area of the Exclusive Economic Zone (EEZ) of each sovereign state "
  "(overseas territories included), for 1950–2019, with countries grouped by the UNCTAD classification of developed (Global North, GN, "
  f"{sum(1 for r in ok if r['Group_UNCTAD'] == 'Global North')} countries) and developing economies (Global South, GS, {sum(1 for r in ok if r['Group_UNCTAD'] == 'Global South')} countries). "
  "UNCTAD groups all of Europe with the developed economies. The classification file first used in this study assigned five European countries of the sample "
  "(Albania, Bosnia and Herzegovina, Montenegro, the Russian Federation, and Ukraine) to the developing economies. They are in the Global North here, and Tables S2c–S2e give the results with the coding of that file.")
h2("Catch series compared")
table(None,
      ["Catch series", "Source", "What is counted", "Unreported catch"],
      [["FAO, national fleet (primary)", "FAO global capture production, FishStat release 2025.1.0", "Landings of the fleet of each country in all waters, as reported to FAO", "Not included"],
       ["SAU, national fleet", "Sea Around Us reconstruction, by fishing country", "Landings of the fleet of each country in the EEZs of all countries. Catches on the high seas are not part of this file.", "Included (reconstructed)"],
       ["SAU, within EEZ (all fleets)", "Sea Around Us reconstruction, allocated to EEZs", "Landings taken inside the EEZ of each country by any fleet", "Included (reconstructed)"],
       ["SAU, within EEZ (own fleet)", "Sea Around Us reconstruction, allocated to EEZs", "Landings taken inside the EEZ of each country by its own fleet", "Included (reconstructed)"]],
      widths=[22, 28, 34, 16], align=["l", "l", "l", "l"], size=9,
      notes=["Discards are excluded from the four series. The same EEZ areas, income series, and country groups are used with all of them. "
             "The difference between the second and the fourth series is the catch that a national fleet takes in the EEZs of other countries. The second series holds no catch from the high seas: "
             f"in every year the world landings allocated to EEZs amount to {min(float(r_['pct_EEZ_of_file']) for r_ in rd(os.path.join(T, 'TableS_SAU_fleet_vs_EEZ.csv'))):.1f}%–{max(float(r_['pct_EEZ_of_file']) for r_ in rd(os.path.join(T, 'TableS_SAU_fleet_vs_EEZ.csv'))):.1f}% of the world landings of the file by fishing country. "
             "The EEZ area of each sovereign state includes that of its overseas territories in all series. FAO reports the catches of overseas territories separately, and the primary FAO series does not add them to the sovereign state. "
             "In the Sea Around Us series they are assigned to the sovereign state. "
             + TERR_NOTE])
h2("Definitions")
table(None, ["Term", "Meaning"],
      [["EKC support", "A country supports the Environmental Kuznets Curve (EKC) when its segmented regression of log10 fishing intensity on log10 GDP per capita has a significant breakpoint (Davies test, p < 0.05), a positive slope before the breakpoint, a negative slope after it, and a 95% confidence interval of the breakpoint inside the observed income range."],
       ["Income", f"GDP per capita at purchasing power parity (PPP): expenditure-side real GDP at chained PPPs (2017 USD) from the Penn World Table 10.01, 1950–2019. For {len(WB_FAO)} countries that are not in the Penn World Table (identified in the column Income series of Table S1), the whole series is the World Bank GDP per capita at PPP in current international dollars, available from 1990. No country combines the two series (sensitivity in Table S2g)."],
       ["Breakpoint income", "GDP per capita (PPP, USD) at which the slope changes (ψ in equation 1 of the main text)."],
       ["Breakpoint timing", "Position of the breakpoint year within the years observed for the country: 0 at the first year, 1 at the last year (equation 2)."],
       ["Δpost", "Decline after the breakpoint: change in log10 fishing intensity for each doubling of income after the breakpoint (equation 3). Δpost = −0.30 is a 50% reduction per doubling. Positive values mean that fishing intensity kept rising."],
       ["Extreme values", "In the comparisons among countries with EKC support of the main text, countries with |Δpost| more than three times the interquartile range above the third quartile are removed (Table S2b lists them for each catch series)."],
       ["HL shift", "Hodges–Lehmann estimate of the difference between groups (GN − GS), reported with the Wilcoxon rank-sum test."],
       ["AR(1) adjusted p", "p-value of the test for a change in slope when the errors follow a first-order autoregressive process (parametric bootstrap). ρ is the first-order autocorrelation of the residuals."],
       ["WGI PC1", "First principal component of the six Worldwide Governance Indicators (Table S3). Higher values mean better governance."]],
      widths=[18, 82], align=["l", "l"], size=9)

# ---- Table S1 (results by country) is the spreadsheet written by build_table_s1() at the end of this script
h1("Tables")

# ---- Table S2: sensitivity of the comparisons
c4 = rd(os.path.join(T, "COMPARISON_4_series.csv"))
sn = {"FAO fleet (flag)": "FAO, national fleet", "SAU fleet (flag)": "SAU, national fleet", "SAU in-EEZ, all fleets": "SAU, within EEZ (all fleets)", "SAU in-EEZ, own fleet": "SAU, within EEZ (own fleet)"}
rows = [{"group": "Breakpoint income (USD) — countries with EKC support"}]
for r in c4:
    rows.append([sn[r["source"]], f'{r["EKC_GN"]} / {r["EKC_GS"]}', money(r["bp_GN"]), money(r["bp_GS"]), money(r["bp_HL"]), fp(r["bp_p"])])
rows.append({"group": "Breakpoint timing (0–1) — countries with EKC support"})
for r in c4:
    rows.append([sn[r["source"]], f'{r["EKC_GN"]} / {r["EKC_GS"]}', fnum(r["Pt_GN"], 2), fnum(r["Pt_GS"], 2), "–", fp(r["Pt_p"])])
rows.append({"group": "Decline after the breakpoint (Δpost) — countries with EKC support"})
for r in c4:
    rows.append([sn[r["source"]], f'{r["EKC_GN"]} / {r["EKC_GS"]}', fnum(r["dpost_GN"], 2), fnum(r["dpost_GS"], 2), f'{fnum(r["dpost_HL"], 2)} ({fnum(r["dpost_lo"], 2)} to {fnum(r["dpost_hi"], 2)})', fp(r["dpost_p"])])
rows.append({"group": "Change after the breakpoint (Δpost) — all fitted countries"})
SRC_DIR = {"FAO fleet (flag)": "FAOmar", "SAU fleet (flag)": "SAU", "SAU in-EEZ, all fleets": "SAUeez", "SAU in-EEZ, own fleet": "SAUeezDom"}
for r in c4:
    ex_ = [x for x in rd(os.path.join(BASE, "results", SRC_DIR[r["source"]], "comparison_GN_GS.csv"))
           if x["group"] == "UNCTAD" and x["country_set"] == "OK" and x["outliers"] == "all" and x["variable"] == "delta_post"][0]
    rows.append([sn[r["source"]], f'{ex_["nGN"]} / {ex_["nGS"]}', fnum(ex_["medGN"], 2), fnum(ex_["medGS"], 2), f'{fnum(ex_["HL"], 2)} ({fnum(ex_["HL_lo"], 2)} to {fnum(ex_["HL_hi"], 2)})', fp(ex_["p_wilcoxon"])])
table("**Table S2.** Sensitivity of the comparisons between the Global North (GN) and the Global South (GS). (a) Comparisons without removing extreme values, for the four catch series. "
      "Part (b) gives the same comparisons after removing the extreme values of |Δpost|, as in Table 2 and Table 4 of the main text.",
      ["Catch series", "n GN / GS", "Median GN", "Median GS", "HL shift, GN − GS (95% CI)", "p"], rows, widths=[32, 12, 12, 12, 22, 10], size=9,
      notes=["p, Wilcoxon rank-sum test. The gap in breakpoint income is present in the four series. Among countries with EKC support, the difference in the decline after the breakpoint is significant only with the Sea Around Us catches of national fleets, and its estimate is smaller in the two series within the EEZ. "
             "The confidence interval of the HL shift is the one associated with the Wilcoxon test for the comparisons among countries with EKC support, and a bootstrap percentile interval (2,000 resamples) for the comparison across all fitted countries."])

# (b) rule of the main text
r3 = rd(os.path.join(T, "TableS_3IQR_rule_by_series.csv"))
vlab = {"bp_income": "Breakpoint income (USD)", "P_time": "Breakpoint timing (0–1)", "delta_post_per_2x": "Decline after the breakpoint (Δpost)"}
rows = []
for v_ in ("bp_income", "P_time", "delta_post_per_2x"):
    rows.append({"group": vlab[v_] + " — countries with EKC support, extreme values removed"})
    for r in [x for x in r3 if x["variable"] == v_]:
        if v_ == "bp_income":
            med = [money(r["medGN"]), money(r["medGS"])]; hl_ = f'{money(r["HL"])} ({money(r["HL_lo"])} to {money(r["HL_hi"])})'
        else:
            d_ = 2
            med = [fnum(r["medGN"], d_), fnum(r["medGS"], d_)]; hl_ = f'{fnum(r["HL"], d_)} ({fnum(r["HL_lo"], d_)} to {fnum(r["HL_hi"], d_)})'
        rows.append([SERIES[r["series"]], countries(r["excluded"]), f'{r["nGN"]} / {r["nGS"]}', med[0], med[1], hl_, fp(r["p_wilcoxon"])])
table("**Table S2 (continued).** (b) Comparisons among countries with EKC support with the rule of the main text: countries with |Δpost| more than three times the interquartile range above the third quartile are removed, separately for each catch series. "
      "These are the values reported in Table 2 and Table 4 of the main text.",
      ["Catch series", "Countries removed", "n GN / GS", "Median GN", "Median GS", "HL shift, GN − GS (95% CI)", "p"], rows, widths=[26, 16, 10, 10, 10, 20, 8],
      align=["l", "l", "r", "r", "r", "r", "r"], size=9,
      notes=["p, Wilcoxon rank-sum test. The confidence interval of the HL shift is the one associated with that test. The same countries are removed from the three comparisons of a series. "
             + (lambda ps: f"With a Bonferroni correction for the four catch series, the smallest p-value of the comparison of Δpost is {min(1, 4*min(ps)):.3f}.")([float(x["p_wilcoxon"]) for x in r3 if x["variable"] == "delta_post_per_2x"])
             + (lambda pw: " Simulated power of the comparison of Δpost with the FAO catches and the observed sample sizes: "
                + ", ".join(f"{float(x['test_power']):.2f} for a shift of {fnum(x['shift_GN_minus_GS'], 2)}" for x in pw if float(x['shift_GN_minus_GS']) in (-0.15, -0.2, -0.25))
                + f" (rejection rate of {float([x for x in pw if float(x['shift_GN_minus_GS']) == 0][0]['test_power']):.2f} with no shift, so the values are approximate).")(rd(os.path.join(BASE, "results", "FAOmar", "delta_post_power.csv")))])

sd = rd(os.path.join(T, "TableS_delta_post_sensitivity.csv"))
srcn = {"FAOmar": "FAO, marine areas (primary)", "SAU": "SAU, national fleet", "FAO": "FAO, all areas including inland waters", "FAOterr": "FAO, catches of overseas territories added to the sovereign state"}
grpn = {"UNCTAD": "UNCTAD developed / developing", "UNCTAD_file": "UNCTAD, five European countries in the GS", "G77": "G77, not members / members", "WB": "World Bank high income / other"}
for part, cset, ttl in (("c", "EKC_ci", "countries with EKC support"), ("d", "OK", "all fitted countries")):
    rows = []
    for src in ("FAOmar", "SAU", "FAO", "FAOterr"):
        rows.append({"group": srcn[src]})
        for grp in (("UNCTAD", "UNCTAD_file", "G77", "WB") if src == "FAOmar" else ("UNCTAD", "G77", "WB")):
            for outl, lab_o in (("all", "all values"), ("without_absdelta_gt1", "|Δpost| ≤ 1")):
                r = [x for x in sd if x["series"] == src and x["group"] == grp and x["country_set"] == cset and x["outliers"] == outl]
                if not r:
                    continue
                r = r[0]
                rows.append([grpn[grp], lab_o, f'{r["nGN"]} / {r["nGS"]}', fnum(r["medGN"], 2), fnum(r["medGS"], 2), f'{fnum(r["HL"], 2)} ({fnum(r["HL_lo"], 2)} to {fnum(r["HL_hi"], 2)})', fp(r["p_wilcoxon"]), fp(r["p_perm_median"])])
    table(f"**Table S2 (continued).** ({part}) Difference in Δpost between groups for alternative definitions of the groups, alternative fleet catch series, and an alternative rule for extreme values: {ttl}.",
          ["Definition of the groups (GN / GS)", "Values included", "n GN / GS", "Median GN", "Median GS", "HL shift (95% CI)", "Wilcoxon p", "Permutation p"], rows,
          widths=[28, 12, 10, 9, 9, 16, 8, 8], align=["l", "l", "r", "r", "r", "r", "r", "r"], size=7.8,
          notes=["|Δpost| ≤ 1 is an alternative rule that removes the countries whose change after the breakpoint exceeds one log10 unit per doubling of income. With the FAO catches and the UNCTAD groups it removes the same countries as the rule of the main text (Cyprus and Vanuatu), "
                 "and with the other series it removes a different set (part b). The EEZ area of each sovereign state includes its overseas territories in all series. In the last series, which includes all FAO areas, their catches are also added to those of the sovereign state. "
                 "UNCTAD, five European countries in the GS: Albania, Bosnia and Herzegovina, Montenegro, the Russian Federation, and Ukraine coded as in the classification file first used (see the guide to this document). "
                 "G77, not members / members follows the list of member states of the Group of 77, except that Singapore, a member, is placed with the countries that are not members. "
                 "World Bank high income / other follows the classification by income for the 2025 fiscal year. "
                 "The confidence interval of the HL shift in this part is a bootstrap percentile interval, so it can differ in the second decimal from the interval of the Wilcoxon test given in parts (a) and (b) for the same comparison. "
                 "Permutation p, permutation test of the difference in medians."])
fq = {s_: rd(os.path.join(BASE, "results", s_, "EKC_frequency_fisher.csv")) for s_ in ("FAOmar", "SAU", "SAUeez", "SAUeezDom")}
rows = []
for defn, lab_d in (("EKC_ci", "EKC support (Davies test)"), ("EKC_AR", "EKC support under the AR(1) adjusted test")):
    rows.append({"group": lab_d})
    for s_, lab_s in SERIES.items():
        for grp in (("UNCTAD", "UNCTAD_file", "G77", "WB") if s_ == "FAOmar" else ("UNCTAD", "UNCTAD_file")):
            r = [x for x in fq[s_] if x["group"] == grp and x["definition"] == defn]
            if not r:
                continue
            r = r[0]
            rows.append([lab_s, grpn[grp], f'{r["GN_EKC"]} / {r["GN_n"]} ({int(float(r["pct_GN"]) + 0.5)}%)', f'{r["GS_EKC"]} / {r["GS_n"]} ({int(float(r["pct_GS"]) + 0.5)}%)', fp(r["fisher_p"])])
table("**Table S2 (continued).** (e) Frequency of EKC support in the Global North and the Global South by catch series, definition of the groups, and test.",
      ["Catch series", "Definition of the groups (GN / GS)", "GN: countries with EKC / total", "GS: countries with EKC / total", "Fisher p"], rows, widths=[24, 30, 18, 18, 10], align=["l", "l", "r", "r", "r"], size=8.8,
      notes=["Under the AR(1) adjusted test the contrast between groups is significant with the FAO catches and not with the Sea Around Us series, in which few breakpoints remain."])

# (f) agreement between series and difference between the two ways of counting
ag = rd(os.path.join(T, "TableS_series_agreement.csv")); gsx = rd(os.path.join(T, "TableS_group_by_series_delta_post.csv"))
_agn = dict(SERIES, FAO="FAO, all areas including inland waters", FAOterr="FAO, all areas, catches of overseas territories added to the sovereign state")
rows = [[_agn[r["series_B"]], r["common_countries"], f'{r["same_status"]} ({100 * int(r["same_status"]) / int(r["common_countries"]):.0f}%)', r["EKC_in_both"], r["only_A"], r["only_B"]] for r in ag]
_t = [r for r in ag if r["series_B"] == "FAOterr"][0]
table("**Table S2 (continued).** (f) Agreement of the EKC classification between the primary FAO series and the other catch series, and difference in the change after the breakpoint between the catch of the national fleet and the catch within the EEZ. "
      "Countries with the same EKC status in the primary FAO series (marine areas) and in each of the other series.",
      ["Series compared with the primary FAO series", "Countries in common", "Same EKC status", "EKC support in both", "Only with the primary FAO series", "Only with the other series"], rows,
      widths=[34, 13, 13, 13, 14, 13], size=9,
      notes=[f"With the catches of overseas territories added to the sovereign state, the EKC status changes in {int(_t['only_A']) + int(_t['only_B'])} country ({countries(_t['countries_only_A'] or _t['countries_only_B'])}, which loses EKC support). " + TERR_NOTE.split(". Its effect")[0] + "."])
_cl = {("EEZ_own_fleet", "all"): "National fleet minus national fleet within its own EEZ: all fitted countries",
       ("EEZ_own_fleet", "EKC_in_both"): "National fleet minus national fleet within its own EEZ: countries with EKC support in both series",
       ("EEZ_all_fleets", "all"): "National fleet minus all fleets within the EEZ: all fitted countries",
       ("EEZ_all_fleets", "EKC_in_both"): "National fleet minus all fleets within the EEZ: countries with EKC support in both series"}
rows = []
for g_ in gsx:
    rows.append({"group": _cl[(g_["comparison"], g_["country_set"])]})
    rows.append(["Global North", g_["nGN"], fnum(g_["median_diff_GN"], 2), fp(g_["p_paired_GN"])])
    rows.append(["Global South", g_["nGS"], fnum(g_["median_diff_GS"], 2), fp(g_["p_paired_GS"])])
    rows.append({"bold": ["Difference between groups (GN − GS)", "", f'HL shift {fnum(g_["HL"], 2)} ({fnum(g_["HL_lo"], 2)} to {fnum(g_["HL_hi"], 2)})', fp(g_["p_wilcoxon"]) + " (rank-sum)"]})
table(None,
      ["Difference in Δpost between the Sea Around Us series by fleet and within the EEZ", "n", "Median difference", "Paired Wilcoxon p"], rows,
      widths=[52, 8, 24, 16], size=9,
      notes=["The difference is Δpost of the catch of the national fleet (in the EEZs of all countries) minus Δpost of the catch taken within the EEZ, for each country. "
             "In the first comparison the catch within the EEZ is that of the national fleet, so the two series differ only by the catch that the fleet takes in the EEZs of other countries. "
             "In the second it is the catch of all fleets, so the two series also differ by the catch of foreign fleets within the EEZ. "
             "A negative difference means a steeper decline in the catch of the fleet than in the catch taken within national waters. Paired Wilcoxon p, signed-rank test of the difference within each group."])

cb_ = rd(os.path.join(T, "TableS_close_breakpoints.csv"))
table(None, ["National fleet minus national fleet within its own EEZ: countries whose two breakpoint incomes differ by less than 0.1 log10 units (26%)", "Countries", "Breakpoints further apart", "n", "Median difference", "Paired Wilcoxon p"],
      [[r["group"], r["n"], r["different_breakpoints"], r["n_close"], fnum(r["median_diff_close"], 2), fp(r["p_paired_close"])] for r in cb_], widths=[44, 10, 14, 6, 12, 14], size=9,
      notes=["The two values of Δpost of a country come from separate regressions, each with its own breakpoint. This part repeats the first comparison above with the countries whose two breakpoints are close, so that the slopes are compared over nearly the same range of income."])

# (g) excluding the countries with World Bank income
wbr = rd(os.path.join(T, "TableS_without_WB_income_countries.csv"))
rows = [[SERIES[r["series"]], countries(r["EKC_WB_removed"]), f'{r["GN_EKC"]} / {r["GN_n"]}', f'{r["GS_EKC"]} / {r["GS_n"]}', fp(r["fisher_p"]),
         f'{money(r["bp_GN"])} / {money(r["bp_GS"])} ({fp(r["bp_p"])})', f'{fnum(r["dpost_GN"], 2)} / {fnum(r["dpost_GS"], 2)} ({fp(r["dpost_p"])})',
         f'{fnum(r["s2_beta"], 3)} ({fnum(r["s2_R2"], 2)}, {r["s2_n"]})'] for r in wbr]
_b = wbr[0]
_loo = {r["country_set"]: r for r in rd(os.path.join(T, "TableS_second_stage_without_influential.csv"))}
assert _loo["all"]["influential_country"] == "TGO" and _loo["without_WB_income"]["influential_country"] == _b["s2_cook_id"]
table(f"**Table S2 (continued).** (g) Main comparisons without the {wbr[0]['countries_WB_removed']} countries whose income series is the World Bank series in current international dollars (column Income series of Table S1, all in the Global South).",
      ["Catch series", "countries with EKC support removed", "GN: EKC / total", "GS: EKC / total", "Fisher p", "Breakpoint income, GN / GS, USD (p)", "Δpost, GN / GS (p)", "Second stage, β (R², n)"], rows,
      widths=[18, 16, 9, 9, 7, 16, 13, 12], align=["l", "l", "r", "r", "r", "r", "r", "r"], size=8.5,
      notes=[f"Countries removed (FAO catches): {', '.join(WB_FAO)}. Breakpoint income and Δpost are medians of the countries with EKC support after removing the extreme values of |Δpost| (rule of the main text). p, Wilcoxon rank-sum test. "
             "The second stage is the weighted model of equation 4 of the main text (Table S4a). "
             f"Without these countries the comparisons lead to the same conclusions as with all countries (Table 4 of the main text). With the FAO catches the medians of Δpost are unchanged and the p-value of the difference between groups is lower (p = {float(_b['dpost_p']):.3f} against 0.071). "
             f"In the weighted FAO model the maximum Cook's distance is {float(_b['s2_cook_max']):.2f} ({NAME.get(_b['s2_cook_id'], _b['s2_cook_id'])}), higher than in the primary model of Table S4 ({float(_loo['all']['cook']):.2f}). "
             f"Without {NAME.get(_b['s2_cook_id'], _b['s2_cook_id'])}, β = {float(_loo['without_WB_income']['beta_without']):.3f} (SE = {float(_loo['without_WB_income']['se_without']):.3f}), R² = {float(_loo['without_WB_income']['R2_without']):.2f}, n = {_loo['without_WB_income']['n_without']}."])

# (h) income that does not grow monotonically; (i) decline against plateau; (j) balanced panel (script 24)
mo = rd(os.path.join(T, "TableS_income_monotonicity.csv")); mox = [r for r in rd(os.path.join(T, "TableS_income_monotonicity_descriptive.csv")) if r["series"] == "FAOmar"]
_setn = {"all countries": "All fitted countries", "nearly monotonic income (rho >= 0.9)": "Income nearly monotonic (ρ ≥ 0.9)", "non-monotonic income (rho < 0.9)": "Income not monotonic (ρ < 0.9)"}
rows = []
for s_, lab_s in SERIES.items():
    rows.append({"group": lab_s})
    for r in [x for x in mo if x["series"] == s_]:
        rows.append([_setn[r["country_set"]], f'{r["GN_yes"]} / {r["GN_n"]} ({float(r["pct_GN"]):.0f}%)', f'{r["GS_yes"]} / {r["GS_n"]} ({float(r["pct_GS"]):.0f}%)', fp(r["fisher_p"])])
_g = {r["group"]: r for r in mox}
table("**Table S2 (continued).** (h) Frequency of EKC support when the income of the country does not grow monotonically. ρ is the Spearman correlation between income and year in the series of each country.",
      ["Countries included", "GN: countries with EKC / total", "GS: countries with EKC / total", "Fisher p"], rows, widths=[40, 22, 22, 16], align=["l", "r", "r", "r"], size=9,
      notes=["The regressions are fitted on income, not on time. Where income falls for long periods, the years after the breakpoint in income are not later years, and the year of the breakpoint is not uniquely defined. "
             f"With the FAO catches, ρ is below 0.9 in {_g['Global North']['rho_below_0.9']} of {_g['Global North']['n']} GN countries and in {_g['Global South']['rho_below_0.9']} of {_g['Global South']['n']} GS countries "
             f"(below 0.5 in {_g['Global North']['rho_below_0.5']} and {_g['Global South']['rho_below_0.5']}), and the income series crosses the breakpoint income more than once in {_g['Global North']['crosses_more_than_once']} and {_g['Global South']['crosses_more_than_once']} countries "
             f"({_g['Global North']['EKC_crosses_more_than_once']} of {_g['Global North']['EKC']} and {_g['Global South']['EKC_crosses_more_than_once']} of {_g['Global South']['EKC']} countries with EKC support). "
             "ρ and the number of crossings of each country are given in Table S1."])
md = rd(os.path.join(T, "TableS_plateau_decline.csv"))
rows = [[SERIES[r["series"]], f'{r["GN_yes"]} / {r["GN_n"]} ({float(r["pct_GN"]):.0f}%)', f'{r["GS_yes"]} / {r["GS_n"]} ({float(r["pct_GS"]):.0f}%)', fp(r["fisher_p"]), f'{r["GN_yes"]} / {r["EKC_GN"]} ({100*int(r["GN_yes"])/int(r["EKC_GN"]):.0f}%)', f'{r["GS_yes"]} / {r["EKC_GS"]} ({100*int(r["GS_yes"])/int(r["EKC_GS"]):.0f}%)', fp(r["fisher_p_among_EKC"]),
         ", ".join(sorted(NAME.get(c_, c_) for c_ in r["plateau_countries"].split()))] for r in md]
table("**Table S2 (continued).** (i) EKC support with a decline after the breakpoint, and plateaus. A decline is a country with EKC support in which the 95% confidence interval of the slope after the breakpoint lies below zero. "
      "The other countries with EKC support are plateaus, in which that slope is negative but not distinguishable from zero.",
      ["Catch series", "GN: EKC with decline / all countries", "GS: EKC with decline / all countries", "Fisher p", "GN: decline / countries with EKC support", "GS: decline / countries with EKC support", "Fisher p", "Countries with a plateau"], rows,
      widths=[14, 11, 11, 6, 11, 11, 6, 30], align=["l", "r", "r", "r", "r", "r", "r", "l"], size=8,
      notes=["The confidence interval of the slope is that of the segmented regression and assumes independent errors. The classification of EKC support of the main text does not require this condition. "
             "The first test compares the groups across all fitted countries. The second compares, among countries with EKC support only, those with a decline against those with a plateau."])
bp_ = rd(os.path.join(T, "TableS_balanced_panel.csv"))
_pn = {"all countries and years": "All countries and years (Figure 2 of the main text)", "balanced 1970-2019": "Countries with data in every year, 1970–2019", "balanced 1950-2019": "Countries with data in every year, 1950–2019"}
_gn = {"All": "All countries", "Global North": "Global North", "Global South": "Global South"}
rows = []
for k_, lab_k in _pn.items():
    rows.append({"group": lab_k})
    for r in [x for x in bp_ if x["panel"] == k_]:
        rows.append([_gn[r["group"]], r["countries"], r["year_of_max"], fnum(r["I_max"], 2), fnum(r["I_2019"], 2), f'{float(r["pct_2019_of_max"]):.0f}%'])
table("**Table S2 (continued).** (j) Aggregated fishing intensity (FAO catches) with a balanced panel of countries.",
      ["Group", "Countries", "Year of maximum", "Maximum (t km⁻² yr⁻¹)", "2019 (t km⁻² yr⁻¹)", "2019 relative to the maximum"], rows, widths=[30, 12, 14, 16, 14, 14], size=9,
      notes=["Fishing intensity is the sum of catches divided by the sum of EEZ areas of the countries with catch and income data. The number of countries in the aggregated series grows over time "
             "(49 in 1950, 121 in 1970, and 148 in 2019), with 12 countries entering in 1990 and 9 in 1992. The balanced panels keep the same countries in every year. "
             "With the countries present from 1970 the pattern of each group is that of Figure 2 of the main text. With the 49 countries present from 1950, the fishing intensity of the Global South also peaks in the 1990s and declines afterward, "
             "so the continued rise of the Global South in Figure 2 comes from the countries that enter the series after 1950."])
# (k) tests for a change in slope, and power of the adjusted test; (l) indicator without a model
pc_ = rd(os.path.join(T, "TableS_slope_change_tests.csv")); pw_ = {r["group"]: r for r in rd(os.path.join(T, "TableS_adjusted_test_power.csv"))}
_gk = {"All": "All countries", "Global North": "Global North", "Global South": "Global South"}
rows = [[_gk[r["group"]], r["countries"], r["davies_p05"], r["adjusted_p05"], r["rho_at_bound_0.95"], r["EKC"], r["EKC_adjusted"],
         f'{float(pw_[r["group"]]["median_typical_power"]):.2f} ({float(pw_[r["group"]]["typical_power_q1"]):.2f}–{float(pw_[r["group"]]["typical_power_q3"]):.2f})', pw_[r["group"]]["countries_typical_power_above_0.8"],
         pw_[r["group"]]["countries_typical_power_below_0.5"], f'{float(pw_[r["group"]]["mean_size"]):.3f}'] for r in pc_]
table("**Table S2 (continued).** (k) Countries with a significant change in slope under each test (FAO catches), and power of the test adjusted for autocorrelation in the countries with EKC support.",
      ["Group", "Fitted countries", "Davies test, p < 0.05", "Adjusted test, p < 0.05", "ρ at its bound of 0.95", "EKC support", "EKC support, adjusted test",
       "Power for a typical break, median (IQR)", "Countries with power ≥ 0.8", "Countries with power < 0.5", "Size of the test"], rows,
      widths=[12, 8, 8, 8, 8, 8, 9, 14, 9, 9, 7], align=["l"] + ["r"] * 10, size=7.8,
      notes=["The first five columns refer to all fitted countries and the others to the countries with EKC support. The Davies test is significant in most countries, so EKC support is decided in practice by the signs of the slopes and the position of the breakpoint. "
             f'Power: for each country with EKC support, 200 series were simulated with its own income series, autocorrelation and innovation variance, around a broken line at its estimated breakpoint whose change in slope is the median of the changes estimated by the segmented regressions in the countries with EKC support ({fnum(pw_["All"]["typical_slope_change"], 2)} per log10 unit of income). '
             "The adjusted test (199 bootstrap replicates) was applied to each series and power is the fraction with p < 0.05. This is the power of the design for a break of typical size. The segmented regressions do not model autocorrelation, and the changes in slope estimated by the adjusted test itself are smaller (median " + fnum(pw_["All"]["median_change_adjusted_test"], 2) + "). "
             f'The power computed with the change in slope estimated in each country is not reported, because it is a function of the p-value of that country (Spearman correlation {fnum(pw_["All"]["rho_own_power_p_value"], 2)}) and cannot explain why a breakpoint was not confirmed. '
             "Size: the same with series simulated around the line without a breakpoint (mean rejection rate at p < 0.05). With 199 replicates the attainable level is 0.045. The residuals were not tested for stationarity."])
im_ = rd(os.path.join(T, "TableS_indicator_without_model.csv"))
rows = [[("two thirds" if abs(float(r["threshold"]) - 2/3) < 1e-6 else f'{float(r["threshold"]):.1f}'), f'{r["GN_yes"]} / {r["GN_n"]} ({100*int(r["GN_yes"])/int(r["GN_n"]):.0f}%)', f'{r["GS_yes"]} / {r["GS_n"]} ({100*int(r["GS_yes"])/int(r["GS_n"]):.0f}%)',
         fp(r["fisher_p"]), f'{r["agrees_with_EKC"]} / {r["countries"]}'] for r in im_]
table("**Table S2 (continued).** (l) Decline of fishing intensity in time, without a model: countries whose mean fishing intensity of the last ten years is below a fraction of their highest running mean of ten years (FAO catches).",
      ["Fraction of the highest mean of ten years", "Global North", "Global South", "Fisher p", "Same status as EKC support"], rows, widths=[30, 20, 20, 12, 18], size=9,
      notes=["The indicator uses neither income nor any test: it compares the last ten years observed in each country with the highest mean of ten consecutive years. The last column counts the countries in which the indicator and EKC support agree."])

# ---- Table S3: PCA of the WGI
v = rd(os.path.join(T, "TableS_PCA_WGI_variance.csv")); c = rd(os.path.join(T, "TableS_PCA_WGI_loadings.csv"))
lab = {"wgi_cc": "Control of Corruption", "wgi_ge": "Government Effectiveness", "wgi_pv": "Political Stability and Absence of Violence/Terrorism",
       "wgi_rl": "Rule of Law", "wgi_rq": "Regulatory Quality", "wgi_va": "Voice and Accountability"}
rows = [[lab.get(r["indicator"], r["indicator"]), fnum(r["PC1"], 3), fnum(r["PC2"], 3)] for r in c]
rows.append({"bold": ["Proportion of variance explained", fnum(v[0]["var_expl"], 3), fnum(v[1]["var_expl"], 3)]})
rows.append(["Cumulative proportion", fnum(v[0]["cumulative"], 3), fnum(v[1]["cumulative"], 3)])
table("**Table S3.** Principal component analysis of the six Worldwide Governance Indicators (WGI): loadings of the first two components and variance explained.",
      ["Indicator", "PC1", "PC2"], rows, widths=[60, 20, 20], size=9.5,
      notes=["The six indicators load almost equally on the first component (PC1), which is used in the main text as the governance score."])

# ---- Table S4: second-stage models
s = rd(os.path.join(T, "TableS_second_stage.csv"))
_o = [x for x in s if x["series"] == "FAOmar" and x["model"] == "OLS_HC3_EKC_ci_all"][0]
names = {"OLS_HC3_EKC_ci_all": "All countries with EKC support", "OLS_HC3_within_Global North": "Global North only",
         "OLS_HC3_within_Global South": "Global South only", "OLS_HC3_EKC_ci_bp>=1996": "Breakpoints from 1996 onward",
         "OLS_HC3_EKC_ci_without_absdelta_gt1": "Excluding countries with |Δpost| > 1", "OLS_HC3_EKC_bh": "EKC support after control of the false discovery rate",
         "OLS_HC3_EKC_AR": "EKC support under the AR(1) adjusted test", "WLS_1/var_EKC_ci_all": "Weighted (1/SE²), no countries removed",
         "WLS_EKC_ci_bp>=1996": "Weighted (1/SE²), breakpoints from 1996 onward"}
order = list(names)
table("**Table S4.** Second stage models of log10 breakpoint income on governance (WGI PC1 at the year closest to the breakpoint, equation 4 of the main text), "
      "for countries with EKC support. (a) Weighted model reported in the main text, for the four catch series.",
      ["Catch series", "n", "Intercept", "β (SE)", "R²", "Change in breakpoint income per unit of PC1"],
      [[SERIES[r["series"]], r["n"], fnum(r["intercept"], 3), f'{fnum(r["beta"], 3)} ({fnum(r["se"], 3)})', fnum(r["R2"], 2), f'+{float(r["pct_per_unit"]):.0f}%']
       for r in rd(os.path.join(T, "TableS_second_stage_main_model.csv")) if r["series"] in SERIES],
      widths=[30, 8, 12, 16, 8, 26], size=9.5,
      notes=["Weights are the inverse of the variance of the log10 breakpoint (1/SE²). Breakpoint incomes beyond 1.5 × the interquartile range were removed before fitting (United Arab Emirates in the four series, and Brunei in the Sea Around Us series). "
             "R² is the unadjusted coefficient of determination (adjusted R² of the FAO model: 0.83). In the FAO model the maximum Cook's distance is 0.79 (Togo). Without Togo, β = " + f"{float(_loo['all']['beta_without']):.3f} (SE = {float(_loo['all']['se_without']):.3f}), R² = {float(_loo['all']['R2_without']):.2f}, n = {_loo['all']['n_without']}."])
rows = []
for src, lab_src in (("FAOmar", "FAO, national fleet"), ("SAU", "SAU, national fleet")):
    rows.append({"group": lab_src})
    for m in order:
        r = [x for x in s if x["series"] == src and x["model"] == m]
        if not r:
            continue
        r = r[0]
        ci = f'{fnum(r["boot_beta_lo"], 3)} to {fnum(r["boot_beta_hi"], 3)}' if r["boot_beta_lo"] not in ("NA", "") else "–"
        rows.append([names[m], r["n"], f'{fnum(r["beta"], 3)} ({fnum(r["se_HC3"], 3)})', ci, fp(r["p_HC3"]), fnum(r["R2"], 2), f'+{float(r["pct_per_unit"]):.0f}%'])
table("**Table S4 (continued).** (b) Sensitivity models. Unless marked as weighted, models are unweighted and no observations are removed.",
      ["Model", "n", "β (SE)", "Bootstrap 95% CI of β", "p", "R²", "Per unit of PC1"], rows, widths=[40, 6, 15, 17, 8, 6, 8], size=9,
      notes=["SE and p are robust to heteroskedasticity (HC3). The bootstrap interval resamples countries (not available for the weighted models).",
             f"Diagnostics of the unweighted model with all countries with EKC support (FAO): Shapiro–Wilk p = {float(_o['shapiro_p']):.2f}, Breusch–Pagan p = {float(_o['bp_test_p']):.2f}, maximum Cook's distance = {float(_o['cook_max']):.2f} (Figure S6)."])
g = rd(os.path.join(T, "TableS_second_stage_group_dummy.csv"))
tn = {"(Intercept)": "Intercept", "wgi_PC1_near_bp": "WGI PC1", "grp_UNCTADGlobal South": "Global South (relative to Global North)"}
rows = []
for src, lab_src in (("FAOmar", "FAO, national fleet"), ("SAU", "SAU, national fleet")):
    gg = [x for x in g if x["series"] == src]
    rows.append({"group": f'{lab_src} (n = {gg[0]["n"]}, R² = {fnum(gg[0]["R2"], 2)})'})
    for r in gg:
        rows.append([tn.get(r["term"], r["term"]), fnum(r["est"], 3), fnum(r["se_HC3"], 3), fp(r["p_HC3"])])
table("**Table S4 (continued).** (c) Unweighted model with a term for the country group.",
      ["Term", "Estimate", "SE (HC3)", "p"], rows, widths=[55, 15, 15, 15], size=9.5,
      notes=["The governance slope remains positive when the difference between groups is included, and the group term is not significant."])

# ---- Table S5: governance, country income, and the breakpoint
A_ = rd(os.path.join(T, "TableS_breakpoint_governance_income.csv")); B_ = rd(os.path.join(T, "TableS_relative_breakpoint_position.csv")); L_ = rd(os.path.join(T, "TableS_logistic_EKC.csv"))
mn = {"lbp ~ PC1": "Governance only", "lbp ~ median income": "Country income only", "lbp ~ PC1 + median income": "Governance and country income", "relative position ~ PC1": "Relative position of the breakpoint ~ governance"}
tm = {"wgi_PC1_near_bp": "WGI PC1", "lmed": "Median log10 income of the country", "pc1_mean": "Mean WGI PC1, 1996–2019", "lmax": "Maximum log10 income of the country", "GS": "Global South (relative to Global North)"}
rows = []
for src in SERIES:
    rows.append({"group": SERIES[src]})
    for r in [x for x in A_ if x["series"] == src]:
        rows.append([mn[r["model"]], tm[r["term"]], f'{fnum(r["est"], 3)} ({fnum(r["se_HC3"], 3)})', fp(r["p_HC3"]), fnum(r["R2"], 2), r["n"]])
_j = [x for x in A_ if x["series"] == "FAOmar" and x["model"] == "lbp ~ PC1 + median income"][0]
table("**Table S5.** Governance, country income, and the breakpoint. (a) Models of log10 breakpoint income of the countries with EKC support on governance (WGI PC1 at the year closest to the breakpoint) and on the income level of the country (median log10 GDP per capita of its series). "
      "The last model of each block uses as response the relative position of the breakpoint within the range of log income of the country (0 at the minimum, 1 at the maximum).",
      ["Model", "Term", "Estimate (SE)", "p", "R²", "n"], rows, widths=[34, 30, 14, 8, 7, 7], align=["l", "l", "r", "r", "r", "r"], size=9,
      notes=["Unweighted models. SE and p are robust to heteroskedasticity (HC3). A breakpoint can only be estimated within the income range that a country has experienced, so the income level of the country is the benchmark against which the association with governance has to be judged: "
             "once it is included, the coefficient of governance is close to zero in the four catch series.",
             f"Diagnostics of the model with governance and country income (FAO): Shapiro–Wilk p = {float(_j['shapiro_p']):.2f}, Breusch–Pagan p = {float(_j['bp_test_p']):.2f}, maximum Cook's distance = {float(_j['cook_max']):.2f}, variance inflation factor = {float(_j['VIF']):.1f}."])
table("**Table S5 (continued).** (b) Relative position of the breakpoint within the range of log income of each country, countries with EKC support.",
      ["Catch series", "n GN / GS", "Median GN", "Median GS", "HL shift, GN − GS", "p"],
      [[SERIES[r["series"]], f'{r["nGN"]} / {r["nGS"]}', fnum(r["P_inc_GN"], 2), fnum(r["P_inc_GS"], 2), fnum(r["HL"], 2), fp(r["p_wilcoxon"])] for r in B_], widths=[34, 13, 13, 13, 17, 10], size=9.5,
      notes=["p, Wilcoxon rank-sum test. In both groups the breakpoint lies near the middle of the income range of the country, somewhat later in the Global North."])
ln = {"EKC ~ PC1": "Governance only", "EKC ~ maximum income": "Income only", "EKC ~ PC1 + maximum income": "Governance and income", "EKC ~ PC1 + maximum income + group": "Governance, income, and group"}
rows = []
for src in SERIES:
    first = [x for x in L_ if x["series"] == src][0]
    rows.append({"group": f'{SERIES[src]} (n = {first["n"]}, {first["events"]} countries with EKC support)'})
    for r in [x for x in L_ if x["series"] == src and x["model"] in ln]:
        rows.append([ln[r["model"]], tm[r["term"]], f'{fnum(r["OR"], 2)} ({fnum(r["OR_lo"], 2)} to {fnum(r["OR_hi"], 2)})', fp(r["p"]), fnum(r["AIC"], 1), fnum(r["AUC"], 2)])
table("**Table S5 (continued).** (c) Logistic regressions of the occurrence of a transition with EKC support in all fitted countries on governance (mean WGI PC1 of 1996–2019) and on the maximum income reached by the country.",
      ["Model", "Term", "Odds ratio (95% CI)", "p", "AIC", "AUC"], rows, widths=[26, 36, 19, 7, 7, 5], align=["l", "l", "r", "r", "r", "r"], size=8.2,
      notes=["Odds ratios are per unit of WGI PC1 and per log10 unit (tenfold increase) of income, with Wald confidence intervals. AUC, area under the receiver operating characteristic curve. "
             "Governance is measured over 1996–2019, after most of the breakpoints, so these models describe an association and not a sequence in time."])

# (d) fisheries management index
fm_ = rd(os.path.join(T, "TableS_management_index_FMI.csv"))
orci = lambda r, k: f'{float(r[k]):.2f} ({float(r[k + "_lo"]):.2f}–{float(r[k + "_hi"]):.2f})'
rows = [[SERIES[r["series"]], f'{r["EKC"]} / {r["without_EKC"]}', f'{float(r["FMI_EKC"]):.2f} / {float(r["FMI_without_EKC"]):.2f}', fp(r["p_wilcoxon"]), orci(r, "OR_FMI"), fp(r["p_FMI"]), f'{float(r["AUC_1"]):.2f}',
         orci(r, "OR_FMI_adj"), fp(r["p_FMI_adj"]), fp(r["p_income"]), f'{float(r["AUC_2"]):.2f}'] for r in fm_]
table("**Table S5 (continued).** (d) Occurrence of a transition with EKC support and the Fisheries Management Index (FMI) of Melnychuk et al. (2017), in the 28 countries that have the index.",
      ["Catch series", "Countries with / without EKC support", "Median FMI, with / without", "Wilcoxon p", "Odds ratio per 0.1 of FMI (95% CI)", "p", "AUC",
       "Odds ratio with maximum income in the model (95% CI)", "p", "p of income", "AUC"], rows, widths=[15, 9, 10, 7, 13, 6, 5, 14, 6, 7, 5], align=["l"] + ["r"] * 10, size=7.8,
      notes=[f'The FMI (0 to 1, higher is better) combines four dimensions (research, management, enforcement, socioeconomics) scored by experts for the main species of each country. Weighted and adjusted values of Table S2 of the source. '
             f'The {fm_[0]["countries"]} countries are {fm_[0]["GN"]} of the Global North and {fm_[0]["GS"]} of the Global South. Logistic regressions of EKC support on the FMI, alone and with the maximum log10 income reached by the country, as in part (c), with Wald confidence intervals. '
             f'Spearman correlation of the FMI with the maximum income {float(fm_[0]["rho_FMI_income"]):.2f} and with the mean WGI PC1 {float(fm_[0]["rho_FMI_WGI"]):.2f}. '
             f'The index is a cross-section made after most of the breakpoints, and with 28 countries the models with two terms are imprecise. In this subset, the median index is {float(fm_[0]["FMI_GN"]):.2f} in the Global North and {float(fm_[0]["FMI_GS"]):.2f} in the Global South (Wilcoxon {"p < 0.001" if float(fm_[0]["p_FMI_group"]) < 0.001 else "p = " + fp(fm_[0]["p_FMI_group"])}), and {fm_[0]["EKC_GN"]} of the {fm_[0]["GN"]} Global North and {fm_[0]["EKC_GS"]} of the {fm_[0]["GS"]} Global South countries have EKC support with the FAO catches, so the index is also confounded with the group.'])

# ---- Table S6: trajectory types
k = rd(os.path.join(T, "TableS_nonEKC_classification.csv"))


def nek(tab, grp):
    return sum(1 for r in tab if r["Group_UNCTAD"] == grp and r["EKC_ci"] == "1")


rows = []
for r in k:
    tab = cf if r["source"] == "FAOmar" else cs
    tot = nek(tab, r["group"]) + sum(int(r[c_]) for c_ in ["EKC-shaped*", "Monotone increase", "U-shape", "Monotone decrease"])
    rows.append([("FAO, national fleet" if r["source"] == "FAOmar" else "SAU, national fleet") + " — " + r["group"], nek(tab, r["group"]), r["EKC-shaped*"], r["Monotone increase"], r["U-shape"], r["Monotone decrease"], tot])
table("**Table S6.** Trajectory types of the countries, defined by the signs of the slopes before and after the breakpoint of the segmented regression. (a) Number of countries in each type.",
      ["Catch series and group", "EKC supported", "EKC-shaped*", "Monotonic increase", "U-shape", "Monotonic decrease", "Total"], rows, widths=[34, 11, 11, 12, 10, 12, 10], size=9.5,
      notes=["EKC-shaped*: positive slope before and negative slope after the breakpoint, without statistical support (Davies test p ≥ 0.05 or breakpoint confidence interval outside the observed income range). "
             "Monotonic increase: both slopes positive. U-shape: negative or flat slope before and positive slope after. Monotonic decrease: both slopes negative or flat."])
rows = []
for grp in ("Global North", "Global South"):
    rows.append({"group": grp})
    for tr in TRAJ:
        rows.append([TRAJ_TXT[tr].split(":")[0], str(n_of(grp, tr)), names_of(grp, tr)])
table("**Table S6 (continued).** (b) Countries in each trajectory type (FAO catches of national fleets). The fitted trajectories are shown in Figures S1 (EKC supported), S2 (Global North without EKC support), and S3a–d (Global South without EKC support).",
      ["Trajectory type", "n", "Countries"], rows, widths=[20, 5, 75], align=["l", "r", "l"], size=9,
      notes=[f"Of the {sum(1 for r in ok if r['Group_UNCTAD'] == 'Global South' and r['Trajectory'] != 'EKC (supported)')} Global South countries without EKC support, " + str(n_of("Global South", "Monotone increase")) + " show a monotonic increase of fishing intensity with income and "
             + str(n_of("Global South", "U-shape")) + " a U-shape, i.e., fishing intensity was rising with income at the highest incomes observed in " + str(n_of("Global South", "Monotone increase") + n_of("Global South", "U-shape"))
             + f" of them. Of the {sum(1 for r in ok if r['Group_UNCTAD'] == 'Global North' and r['Trajectory'] != 'EKC (supported)')} Global North countries without EKC support, it was rising at the highest incomes observed in " + str(n_of("Global North", "Monotone increase") + n_of("Global North", "U-shape")) + ".",
             "Not modeled for lack of data (fewer than 12 annual observations or a ratio of maximum to minimum income below 1.8): " + ", ".join(skipped) + ". "
             "Four of these countries have data in 2019 and are included in the aggregated trajectories of Figure 2 of the main text."])

# ---- Table S7: where fleets fish, and trade
ex = rd(os.path.join(T, "EXTERNALIZATION_by_group_decade.csv")); tr_ = rd(os.path.join(T, "TRADE_by_group_decade.csv"))
rows = []
for grp in ("Global North", "Global South"):
    rows.append({"group": grp})
    for r in [x for x in ex if x["grp"] == grp]:
        rows.append([r["dec"] + "s", fnum(r["fleet"], 1), fnum(r["own_in_eez"], 1), fnum(100 * float(r["share_fleet_outside"]), 0) + "%", fnum(r["foreign_in_eez"], 1), fnum(100 * float(r["share_foreign_in_eez"]), 0) + "%"])
table("**Table S7.** Where national fleets fish, and trade in fishery products, by group and decade. (a) Landings of national fleets and landings inside the EEZ (Sea Around Us, million tonnes per decade).",
      ["Decade", "Landings of the national fleets, all EEZs", "Of which inside their own EEZ", "Share taken outside their own EEZ", "Landings of foreign fleets inside the EEZ", "Foreign share of landings inside the EEZ"],
      rows, widths=[10, 20, 17, 17, 19, 17], size=9,
      notes=["The share taken outside the own EEZ is the difference between the landings of the national fleets and their landings inside their own EEZ, divided by the landings of the national fleets."])
rows = []
for grp in ("Global North", "Global South"):
    rows.append({"group": grp})
    for r in [x for x in tr_ if x["grp_UNCTAD"] == grp]:
        lab_d = r["dec"] + "s" + (" (from 1976)" if r["dec"] == "1970" else "")
        rows.append([lab_d, fnum(r["imp_Mt_yr"], 1), fnum(r["exp_Mt_yr"], 1), fnum(r["net_imp_Mt_yr"], 1), fnum(r["catch_Mt_yr"], 1), fnum(100 * float(r["net_imp_over_catch"]), 0) + "%"])
table("**Table S7 (continued).** (b) Trade in fishery products (FAO, million tonnes of product weight per year) relative to the catch of the national fleets (FAO, million tonnes live weight per year).",
      ["Decade", "Imports", "Exports", "Net imports", "Catch of national fleets", "Net imports relative to catch"], rows, widths=[18, 14, 14, 14, 20, 20], size=9,
      notes=["Negative net imports are net exports. Trade is in product weight and catch in live weight, so the ratio shows the direction and the trend of the net flow, not its exact size. "
             "The decades include all countries with data in each year, so the set of countries changes in 1992 (part d)."])
ds_ = rd(os.path.join(T, "TableS_destination_catch_outside_EEZ.csv"))
_exc = max(float(x["pct_eez_GN"]) + float(x["pct_eez_GS"]) - float(x["pct_outside"]) for x in rd(os.path.join(T, "TableS_destination_catch_outside_EEZ_annual.csv")) if x["grp"] == "Global North")
rows = []
for grp in ("Global North", "Global South"):
    rows.append({"group": grp + " fleets"})
    for r in [x for x in ds_ if x["grp"] == grp]:
        rows.append([r["year"], f'{float(r["pct_outside"]):.0f}%', f'{float(r["pct_eez_GN"]):.0f}%', f'{float(r["pct_eez_GS"]):.0f}%'])
table("**Table S7 (continued).** (c) Destination of the catch that national fleets take outside their own EEZ (Sea Around Us, percentage of the landings of the fleets of each group).",
      ["Year", "Taken outside their own EEZ", "In the EEZs of other Global North countries" , "In the EEZs of Global South countries"], rows, widths=[16, 26, 29, 29], size=9,
      notes=["For Global South fleets the third column is the catch taken in the EEZs of Global North countries and the fourth the catch taken in the EEZs of other Global South countries. "
             "The first column is the difference between the landings of the fleets and their landings in their own EEZ, as in part (a) and in Figure 7c of the main text. The other two are the landings allocated to the EEZs of other countries, shown for the Global North fleets in Figure 7d of the main text. "
             f"Their sum exceeds the first column by up to {_exc:.1f} percentage points over the annual series because the two quantities come from different files of the database. Catches on the high seas are not part of these series."])

# (d) net imports with a constant set of countries, and by country before and after the breakpoint
cc_ = rd(os.path.join(T, "TableS_trade_constant_set.csv")); cp_ = rd(os.path.join(T, "TableS_trade_by_country_breakpoint.csv"))
_lab = {"all": "All countries with data in each year", "constant": "Countries with data in every year, 1976–2019"}
rows = []
for cset in ("constant", "all"):
    rows.append({"group": _lab[cset]})
    for r in [x for x in cc_ if x["country_set"] == cset]:
        rows.append([r["grp"], f'{r["countries_1976"]} / {r["countries_2019"]}', fnum(r["r_1976"], 0) + "%", f'{fnum(r["r_max"], 0)}% ({r["year_of_max"]})', f'{fnum(r["r_min"], 0)}% ({r["year_of_min"]})', fnum(r["r_2019"], 0) + "%"])
_ent = [x for x in cc_ if x["country_set"] == "all" and x["grp"] == "Global North"][0]["enter_later"].split()
table("**Table S7 (continued).** (d) Net imports of fishery products relative to the catch of the national fleets (FAO), with all countries and with a constant set of countries.",
      ["Group", "Countries in 1976 / 2019", "1976", "Maximum (year)", "Minimum (year)", "2019"], rows, widths=[24, 18, 10, 18, 18, 12], size=9,
      notes=[f"Figure 7e of the main text uses the constant set. {len(_ent)} Global North countries enter the FAO statistics after 1976 ({countries(','.join(_ent))}): FAO reports the Soviet Union and Yugoslavia as single entities until 1991, "
             "and these are not part of the panel. Together, the countries that enter are net exporters, because of Russia, so the ratio with all countries is lower from 1992 for a reason of composition."])
rows = [[r["group"] if not r["group"].startswith("All") else "All EKC countries: Spearman correlation between the change and Δpost", r["n"],
         fnum(r["ratio_before"], 2) if r["ratio_before"] not in ("", "NA") else "–", fnum(r["ratio_after"], 2) if r["ratio_after"] not in ("", "NA") else "–", fnum(r["median_change"], 2), fp(r["p_paired"])] for r in cp_]
table(None, ["Countries with EKC support (FAO) and trade data before and after the breakpoint", "n", "Net imports / catch, before", "After", "Median change (or ρ)", "p"], rows,
      widths=[44, 6, 14, 10, 14, 12], size=9,
      notes=["Ratio of the sums of net imports and of catch over the years before and after the breakpoint year, for countries with at least four years of trade data on each side. p, paired Wilcoxon signed-rank test within each group, and test of the Spearman correlation in the last row. "
             "Net imports rise after the breakpoint in both groups, and the change is not related to the strength of the decline."])
# (e) fleets of the former Soviet Union and of Japan
su_ = rd(os.path.join(T, "TableS_fleets_exUSSR_Japan.csv"))
rows = [[("Fall, 1971 to 2019" if r["item"].startswith("fall") else r["item"]), fnum(r["GN_Mt"], 1), fnum(r["exUSSR_Mt"], 1), f'{float(r["pct_exUSSR"]):.0f}%', fnum(r["Japan_Mt"], 1), f'{float(r["pct_Japan"]):.0f}%'] for r in su_]
table("**Table S7 (continued).** (e) Catch of Global North fleets in the EEZs of other countries (Sea Around Us, million tonnes), and the part taken by the fleets of the states of the former Soviet Union and of Japan.",
      ["Year", "Global North fleets", "Former Soviet Union", "Share", "Japan", "Share"], rows, widths=[22, 18, 18, 10, 14, 10], size=9,
      notes=["Former Soviet Union: the fleets of Estonia, Latvia, Lithuania, the Russian Federation, and Ukraine, to which the Sea Around Us assigns the Soviet catches from 1950. Same fleets and years as Figure 7c and 7d of the main text."])

# ---- Figures
h1("Figures")
F0 = os.path.join(FIG, "original_FAO"); FS = os.path.join(FIG, "supplement_FAO")
# ranges of countries on the two pages of the monotonic increase (same split as 18_fig_supp_noEKC_pages.R: sorted by name, first half rounded up)
_inc = sorted(r["Country"] for r in ok if r["Group_UNCTAD"] == "Global South" and r["Trajectory"] == "Monotone increase"); _h = (len(_inc) + 1) // 2
_rng = lambda v: f"{v[0]} to {v[-1]}"
_ndec = sum(1 for r in ok if r["Group_UNCTAD"] == "Global South" and r["Trajectory"] == "Monotone decrease")
figure([(os.path.join(F0, "Fig_S_all_trajectories.png"), "FigS1.png")],
       "**Figure S1.** Phase trajectories of fishing intensity against GDP per capita (PPP) for the 47 countries with EKC support (FAO catches), with the fitted segmented regression (black line) and its 95% confidence band. "
       "Global North countries in blue and Global South countries in orange. The number in each panel is the income at the breakpoint (BP, USD). All panels share the same horizontal scale.")
figure([(os.path.join(FS, "Fig_S2_noEKC_GN.png"), "FigS2.png")],
       f"**Figure S2.** Phase trajectories of the {sum(1 for r in ok if r['Group_UNCTAD'] == 'Global North' and r['Trajectory'] != 'EKC (supported)')} Global North countries without EKC support (FAO catches), with the fitted segmented regression colored by trajectory type (Table S6). The dotted vertical line marks the estimated breakpoint. These trajectories do not meet the criteria of EKC support. Axes are free in each panel.")
figure([(os.path.join(FS, "Fig_S3a_GS_increase_1.png"), "FigS3a.png")],
       "**Figure S3a.** Phase trajectories of the Global South countries without EKC support (FAO catches): monotonic increase, " + _rng(_inc[:_h]) + ". Fitted segmented regression colored by trajectory type. The dotted vertical line marks the estimated breakpoint. These trajectories do not meet the criteria of EKC support. Axes are free in each panel.")
figure([(os.path.join(FS, "Fig_S3b_GS_increase_2.png"), "FigS3b.png")],
       "**Figure S3b.** As Figure S3a: monotonic increase, " + _rng(_inc[_h:]) + ".")
figure([(os.path.join(FS, "Fig_S3c_GS_Ushape.png"), "FigS3c.png")],
       "**Figure S3c.** As Figure S3a: U-shaped trajectories, in which fishing intensity declined or was flat before the estimated breakpoint and increased after it.")
figure([(os.path.join(FS, "Fig_S3d_GS_EKCshaped_decrease.png"), "FigS3d.png")],
       "**Figure S3d.** As Figure S3a: EKC-shaped trajectories without statistical support" + (" (blue) and the monotonic decrease (green)." if _ndec else "."))
figure([(os.path.join(F0, "Fig_S_autocorrelation.png"), "FigS4.png")],
       "**Figure S4.** Serial correlation in the country models. (a) Distribution of the first-order autocorrelation (ρ) of the residuals. The dashed line is the median. (b) p-values of the Davies test against the p-values of the test for a change in slope under AR(1) errors, on a −log10 scale. Global North in blue and Global South in orange. Filled symbols are countries with EKC support. The dotted lines mark p = 0.05 for each test and the dashed gray line marks equal p-values.")
figure([(os.path.join(F0, "Fig_6_unscaled.png"), "FigS5.png")],
       "**Figure S5.** Phase trajectories of the 12 countries of Figure 4 of the main text with free axis scales. BP is the income at the breakpoint (USD) and Post is the decline after the breakpoint (Δpost) per doubling of income, as in Figure 4.", 5.4)
figure([(os.path.join(F0, "Fig_S_diag_second_stage.png"), "FigS6.png")],
       "**Figure S6.** Diagnostics of the unweighted second stage model of log10 breakpoint income on WGI PC1 (FAO catches). (a) Residuals against fitted values. (b) Normal quantile plot of the standardized residuals. (c) Cook's distance of each country. The dashed line is 4/n. (d) Standardized residuals against leverage, with symbol size proportional to Cook's distance. Global North in blue and Global South in orange. Labels in (a) mark standardized residuals above 2 in absolute value, and in (d) Cook's distances above 4/n.", 5.6)
figure([(os.path.join(FIG, "manuscript_6fig_SAU", "Fig_2.png"), "FigS7a.png"), (os.path.join(FIG, "manuscript_6fig_SAU", "Fig_3b.png"), "FigS7b.png")],
       "**Figure S7.** Figures 2 and 3 of the main text estimated with the Sea Around Us catches of national fleets.")
figure([(os.path.join(FIG, "manuscript_6fig_SAUeez", "Fig_2.png"), "FigS8a.png"), (os.path.join(FIG, "manuscript_6fig_SAUeez", "Fig_3b.png"), "FigS8b.png")],
       "**Figure S8.** Figures 2 and 3 of the main text estimated with the Sea Around Us catches taken within the EEZ of each country by all fleets.")


# ================================================================ EMITTERS
def inline_html(t):
    t = html.escape(t, quote=False)
    t = re.sub(r"\*\*(.+?)\*\*", r"<b>\1</b>", t)
    return t


def split_runs(t):
    """[(text, bold)] from **bold** markup."""
    out = []
    for i, part in enumerate(re.split(r"\*\*(.+?)\*\*", t)):
        if part:
            out.append((part, i % 2 == 1))
    return out


CSS = """
@page { size: A4; margin: 18mm 18mm 18mm 18mm; @bottom-center { content: counter(page); font: 9pt 'Times New Roman', serif; } }
@page wide { size: A4 landscape; margin: 15mm 15mm 16mm 15mm; @bottom-center { content: counter(page); font: 9pt 'Times New Roman', serif; } }
html { font: 10.5pt/1.35 'Times New Roman', Times, serif; color: #000; }
body { margin: 0; }
h1 { font-size: 14pt; margin: 0 0 8pt; break-after: avoid; }
h2 { font-size: 11.5pt; margin: 14pt 0 5pt; break-after: avoid; }
.title h1 { font-size: 18pt; margin: 30mm 0 10pt; } .title .t { font-size: 13pt; font-style: italic; margin: 0 0 14pt; } .title .a { margin: 0 0 30pt; }
p { margin: 0 0 6pt; } .toc p { margin: 0 0 3pt; }
.cap { margin: 14pt 0 4pt; break-after: avoid; } .note { font-size: 8.5pt; line-height: 1.3; margin: 3pt 0 0; }
table { border-collapse: collapse; width: 100%; font-variant-numeric: tabular-nums; border-top: 1.2pt solid #000; border-bottom: 1.2pt solid #000; margin: 0; }
thead { display: table-header-group; } tr { break-inside: avoid; }
th { border-bottom: 0.6pt solid #000; font-weight: bold; vertical-align: bottom; padding: 3pt 4pt; }
td { vertical-align: top; padding: 1.8pt 4pt; } td.r { white-space: nowrap; }
.l { text-align: left; } .r { text-align: right; }
tr.g { break-after: avoid; }
tr.g td { font-weight: bold; font-style: italic; background: #f0f0f0; border-top: 0.4pt solid #999; padding-top: 3pt; padding-bottom: 3pt; }
tr.b td { font-weight: bold; }
.tblock { margin: 0 0 16pt; } .tblock.keep { break-inside: avoid; }
/* a long table may continue on the next page, but its caption must start with at least a few rows below it */
.need { break-inside: avoid; } .need .room { height: 34mm; } .need + table { margin-top: -34mm; }
figure { margin: 0 0 14pt; break-inside: avoid; text-align: center; } figure img { max-width: 100%; max-height: 215mm; } figcaption { text-align: left; margin-top: 5pt; }
.pb { break-before: page; } .wide { page: wide; }
"""


def build_html():
    o = ["<!doctype html><html lang='en'><head><meta charset='utf-8'><title>Supporting Information</title><style>" + CSS + "</style></head><body>"]
    wide = False; pb = False; toc = False

    def cls(extra=""):
        nonlocal pb
        c = (extra + (" pb" if pb else "")).strip(); pb = False
        return f" class='{c}'" if c else ""

    for e in E:
        k = e[0]
        if k == "title":
            o.append(f"<div class='title'><h1>{html.escape(e[1])}</h1><p class='t'>{html.escape(e[2])}</p><p class='a'>{html.escape(e[3])}</p></div>")
        elif k == "h1":
            if toc:
                o.append("</div>"); toc = False
            o.append(f"<h1{cls()}>{inline_html(e[1])}</h1>")
            if e[1] == "Contents":
                o.append("<div class='toc'>"); toc = True
        elif k == "h2":
            o.append(f"<h2{cls()}>{inline_html(e[1])}</h2>")
        elif k == "p":
            o.append(f"<p{cls()}>{inline_html(e[1])}</p>")
        elif k == "pb":
            pb = True
        elif k == "land":
            if e[1] and not wide:
                o.append("<div class='wide'>"); wide = True; pb = False
            elif not e[1] and wide:
                o.append("</div>"); wide = False; pb = False
        elif k == "table":
            d = e[1]; tot = sum(d["widths"])
            small = d["caption"] and len(d["rows"]) <= 12      # a short table stays whole on one page
            o.append(f"<div{cls('tblock keep' if small else 'tblock')}>")
            if d["caption"] and small:
                o.append(f"<p class='cap'>{inline_html(d['caption'])}</p>")
            elif d["caption"]:
                o.append(f"<div class='need'><p class='cap'>{inline_html(d['caption'])}</p><div class='room'></div></div>")
            o.append(f"<table style='font-size:{d['size']}pt'><colgroup>" + "".join(f"<col style='width:{100 * w / tot:.2f}%'>" for w in d["widths"]) + "</colgroup>")
            o.append("<thead><tr>" + "".join(f"<th class='{a}'>{inline_html(str(h))}</th>" for h, a in zip(d["head"], d["align"])) + "</tr></thead><tbody>")
            for r in d["rows"]:
                if isinstance(r, dict) and "group" in r:
                    o.append(f"<tr class='g'><td colspan='{len(d['head'])}'>{inline_html(r['group'])}</td></tr>")
                else:
                    b = isinstance(r, dict); cells = r["bold"] if b else r
                    o.append(f"<tr{' class=\"b\"' if b else ''}>" + "".join(f"<td class='{a}'>{inline_html(str(c_))}</td>" for c_, a in zip(cells, d["align"])) + "</tr>")
            o.append("</tbody></table>")
            for n_ in d["notes"]:
                o.append(f"<p class='note'>{inline_html(n_)}</p>")
            o.append("</div>")
        elif k == "fig":
            d = e[1]
            o.append(f"<figure{cls()}>")
            for src, name in d["files"]:
                dst, _ = img(src, name)
                o.append(f"<img src='img/{name}' style='width:{d['width']}in'>")
            o.append(f"<figcaption>{inline_html(d['caption'])}</figcaption></figure>")
    if wide:
        o.append("</div>")
    o.append("</body></html>")
    open(os.path.join(OUT, "Supporting_information.html"), "w", encoding="utf8").write("\n".join(o))


def build_docx():
    from docx import Document
    from docx.shared import Pt, Cm, Inches, RGBColor
    from docx.enum.section import WD_ORIENT, WD_SECTION
    from docx.enum.text import WD_ALIGN_PARAGRAPH, WD_BREAK
    from docx.enum.table import WD_TABLE_ALIGNMENT
    from docx.oxml.ns import qn
    from docx.oxml import OxmlElement

    doc = Document()
    import datetime
    cp = doc.core_properties; cp.author = "Montero et al."; cp.title = "Supporting information. " + TITLE; cp.comments = ""
    cp.created = cp.modified = datetime.datetime.now(datetime.timezone.utc).replace(tzinfo=None, microsecond=0)
    st = doc.styles["Normal"]; st.font.name = "Times New Roman"; st.font.size = Pt(10.5)
    st.element.rPr.rFonts.set(qn("w:eastAsia"), "Times New Roman")
    st.paragraph_format.space_after = Pt(5); st.paragraph_format.space_before = Pt(0)
    sec = doc.sections[0]
    sec.page_width, sec.page_height = Cm(21.0), Cm(29.7)
    for m in ("left_margin", "right_margin", "top_margin", "bottom_margin"):
        setattr(sec, m, Cm(2.0))
    state = {"wide": False, "pb": False}

    def text_width():
        s_ = doc.sections[-1]
        return s_.page_width - s_.left_margin - s_.right_margin

    def add_runs(par, t, size=None, bold=False, italic=False):
        for txt, b in split_runs(t):
            r = par.add_run(txt); r.bold = bool(b or bold); r.italic = italic
            if size:
                r.font.size = Pt(size)
        return par

    def para(t="", size=None, bold=False, italic=False, keep=False, after=None, before=None, align=None):
        par = doc.add_paragraph()
        if state["pb"]:
            par.paragraph_format.page_break_before = True; state["pb"] = False
        if t:
            add_runs(par, t, size, bold, italic)
        if keep:
            par.paragraph_format.keep_with_next = True
        if after is not None:
            par.paragraph_format.space_after = Pt(after)
        if before is not None:
            par.paragraph_format.space_before = Pt(before)
        if align:
            par.alignment = align
        return par

    def set_cell_border(cell, **kw):
        tcPr = cell._tc.get_or_add_tcPr(); b = tcPr.find(qn("w:tcBorders"))
        if b is None:
            b = OxmlElement("w:tcBorders"); tcPr.append(b)
        for edge, sz in kw.items():
            el = b.find(qn(f"w:{edge}"))
            if el is None:
                el = OxmlElement(f"w:{edge}"); b.append(el)
            el.set(qn("w:val"), "single"); el.set(qn("w:sz"), str(sz)); el.set(qn("w:space"), "0"); el.set(qn("w:color"), "000000")

    def shade(cell, fill):
        tcPr = cell._tc.get_or_add_tcPr(); sh = OxmlElement("w:shd")
        sh.set(qn("w:val"), "clear"); sh.set(qn("w:color"), "auto"); sh.set(qn("w:fill"), fill); tcPr.append(sh)

    def cell_text(cell, t, size, align, bold=False, italic=False):
        par = cell.paragraphs[0]; par.paragraph_format.space_after = Pt(0); par.paragraph_format.space_before = Pt(0)
        par.alignment = WD_ALIGN_PARAGRAPH.RIGHT if align == "r" else WD_ALIGN_PARAGRAPH.LEFT
        add_runs(par, str(t), size, bold, italic)

    def add_table(d):
        ncol = len(d["head"]); tw = text_width(); tot = sum(d["widths"]); ws = [int(tw * w / tot) for w in d["widths"]]
        tb = doc.add_table(rows=1, cols=ncol); tb.alignment = WD_TABLE_ALIGNMENT.CENTER; tb.autofit = False
        tblPr = tb._tbl.tblPr
        # tb.autofit = False already writes <w:tblLayout w:type="fixed"/>; child elements of tblPr must keep the order of the schema
        mar = OxmlElement("w:tblCellMar")
        for side, v_ in (("top", 20), ("left", 70), ("bottom", 20), ("right", 70)):
            el = OxmlElement(f"w:{side}"); el.set(qn("w:w"), str(v_)); el.set(qn("w:type"), "dxa"); mar.append(el)
        look = tblPr.find(qn("w:tblLook"))
        if look is not None:
            look.addprevious(mar)
        else:
            tblPr.append(mar)
        hdr = tb.rows[0]
        trPr = hdr._tr.get_or_add_trPr(); th = OxmlElement("w:tblHeader"); th.set(qn("w:val"), "true"); trPr.append(th)
        for i, (h_, a) in enumerate(zip(d["head"], d["align"])):
            c_ = hdr.cells[i]; c_.width = ws[i]; cell_text(c_, h_, d["size"], a, bold=True); set_cell_border(c_, top=12, bottom=6)
        for r in d["rows"]:
            row = tb.add_row()
            cant = OxmlElement("w:cantSplit"); cant.set(qn("w:val"), "true"); row._tr.get_or_add_trPr().append(cant)
            if isinstance(r, dict) and "group" in r:
                m = row.cells[0].merge(row.cells[ncol - 1]); cell_text(m, r["group"], d["size"], "l", bold=True, italic=True); shade(m, "F0F0F0")
            else:
                b = isinstance(r, dict); cells = r["bold"] if b else r
                for i, (c_txt, a) in enumerate(zip(cells, d["align"])):
                    c_ = row.cells[i]; c_.width = ws[i]; cell_text(c_, c_txt, d["size"], a, bold=b)
        for c_ in tb.rows[-1].cells:
            set_cell_border(c_, bottom=12)

    for e in E:
        k = e[0]
        if k == "title":
            para(e[1], size=18, bold=True, before=90, after=10)
            para(e[2], size=13, italic=True, after=14)
            para(e[3], after=30)
        elif k == "h1":
            para(e[1], size=14, bold=True, keep=True, after=8)
        elif k == "h2":
            para(e[1], size=11.5, bold=True, keep=True, before=12, after=5)
        elif k == "p":
            para(e[1])
        elif k == "pb":
            state["pb"] = True
        elif k == "land":
            if e[1] != state["wide"]:
                s_ = doc.add_section(WD_SECTION.NEW_PAGE)
                if e[1]:
                    s_.orientation = WD_ORIENT.LANDSCAPE; s_.page_width, s_.page_height = Cm(29.7), Cm(21.0)
                    for m in ("left_margin", "right_margin", "top_margin", "bottom_margin"):
                        setattr(s_, m, Cm(1.5))
                else:
                    s_.orientation = WD_ORIENT.PORTRAIT; s_.page_width, s_.page_height = Cm(21.0), Cm(29.7)
                    for m in ("left_margin", "right_margin", "top_margin", "bottom_margin"):
                        setattr(s_, m, Cm(2.0))
                state["wide"] = e[1]; state["pb"] = False
        elif k == "table":
            d = e[1]
            if d["caption"]:
                para(d["caption"], keep=True, before=10, after=4)
            elif state["pb"]:
                para("")
            add_table(d)
            for i, n_ in enumerate(d["notes"]):
                para(n_, size=8.5, before=3 if i == 0 else 0, after=2)
            para("", after=6)
        elif k == "fig":
            d = e[1]; first = True
            for src, name in d["files"]:
                dst, (w_, h_) = img(src, name)
                par = doc.add_paragraph(); par.alignment = WD_ALIGN_PARAGRAPH.CENTER; par.paragraph_format.keep_with_next = True
                if state["pb"] and first:
                    par.paragraph_format.page_break_before = True; state["pb"] = False
                width = Inches(min(d["width"], 6.6)); maxh = Inches(8.3)
                if width * h_ / w_ > maxh:
                    width = int(maxh * w_ / h_)
                par.add_run().add_picture(dst, width=width); first = False
            para(d["caption"], after=14)
    # page numbers in the footer of every section
    for s_ in doc.sections:
        s_.footer.is_linked_to_previous = False
        fp_ = s_.footer.paragraphs[0]; fp_.alignment = WD_ALIGN_PARAGRAPH.CENTER
        run = fp_.add_run()
        for tag, txt in (("begin", None), (None, "PAGE"), ("end", None)):
            if tag:
                fc = OxmlElement("w:fldChar"); fc.set(qn("w:fldCharType"), tag); run._r.append(fc)
            else:
                it = OxmlElement("w:instrText"); it.set(qn("xml:space"), "preserve"); it.text = txt; run._r.append(it)
        run.font.size = Pt(9)
    # settings: valid zoom attribute, and keep the embedded pictures at full resolution when the file is saved in Word
    se = doc.settings.element
    z = se.find(qn("w:zoom"))
    if z is not None and z.get(qn("w:percent")) is None:
        z.set(qn("w:percent"), "100")
    doc.save(os.path.join(OUT, "Supporting_information.docx"))


build_html()
build_docx()
print("ok:", len(E), "elements ->", OUT)

def build_table_s1():
    """Table S1: country-level results for the four catch series (one sheet each) with a description sheet."""
    from openpyxl import Workbook
    from openpyxl.styles import Font, Alignment
    name = NAME
    cols = [("iso3", "ISO3", "ISO 3166-1 alpha-3 code of the sovereign state"), ("country", "Country", "Country name"),
            ("grp_UNCTAD", "Group", "UNCTAD classification: Global North = developed economies (all of Europe included), Global South = developing economies"),
            ("status", "Model status", "OK = segmented regression fitted. SKIP_insufficient_data = fewer than 12 annual observations or income ratio below 1.8"),
            ("n", "Years (n)", "Number of annual observations used"), ("y_min", "First year", "First year used"), ("y_max", "Last year", "Last year used"),
            ("income_source", "Income series", "PWT 10.01 = Penn World Table 10.01, chained PPPs in 2017 USD. World Bank = GDP per capita at PPP in current international dollars (countries not in the Penn World Table)"),
            ("bp_income", "Breakpoint income (USD)", "GDP per capita (PPP, USD) at the estimated breakpoint"),
            ("ci_lo", "CI 95% low", "Lower limit of the 95% confidence interval of the breakpoint income"), ("ci_hi", "CI 95% high", "Upper limit of the 95% confidence interval of the breakpoint income"),
            ("ci_in_range", "CI inside income range", "TRUE when the confidence interval lies within the observed income range"),
            ("bp_year", "Breakpoint year", "Year with the income closest to the breakpoint income"), ("P_time", "Timing", "Position of the breakpoint year within the observed years (0 = first year, 1 = last year)"),
            ("slope_pre", "Slope before", "Slope before the breakpoint (log10 fishing intensity per log10 income)"), ("slope_post", "Slope after", "Slope after the breakpoint"),
            ("delta_post_per_2x", "Delta post", "Change in log10 fishing intensity per doubling of income after the breakpoint (slope after x log10(2))"),
            ("davies_p", "Davies p", "p-value of the Davies test for a change in slope"), ("ar_p", "AR(1) adjusted p", "p-value of the test for a change in slope under AR(1) errors (parametric bootstrap)"),
            ("ar_rho", "rho", "First-order autocorrelation of the residuals (bounded at 0.95)"), ("EKC_ci", "EKC support", "1 = meets the four criteria of EKC support of the main text"),
            ("EKC_AR", "EKC support, AR(1) adjusted", "1 = EKC criteria met with the AR(1) adjusted p-value instead of the Davies test"),
            ("slope_post_lo", "Slope after, CI 95% low", "Lower limit of the 95% confidence interval of the slope after the breakpoint"), ("slope_post_hi", "Slope after, CI 95% high", "Upper limit of the 95% confidence interval of the slope after the breakpoint"),
            ("EKC_decline", "EKC support with decline", "1 = EKC support and upper limit of the confidence interval of the slope after the breakpoint below zero. EKC support with 0 here is a plateau (Table S2i)"),
            ("rho_income_year", "Correlation of income with year", "Spearman correlation between income and year in the series of the country (Table S2h)"),
            ("breakpoint_crossings", "Crossings of the breakpoint income", "Number of times the income series crosses the breakpoint income in chronological order"),
            ("trajectory", "Trajectory type", "Classification by the signs of the slopes before and after the breakpoint (Table S6)"),
            ("wgi_PC1_near_bp", "WGI PC1 near breakpoint", "First principal component of the Worldwide Governance Indicators at the year closest to the breakpoint (1996 for earlier breakpoints)")]
    sheets = [("FAOmar", "FAO national fleet", "Primary series: marine catches of national fleets reported to FAO (areas 18-88)"),
              ("SAU", "SAU national fleet", "Sea Around Us reconstruction, landings of national fleets in the EEZs of all countries (no catch from the high seas)"),
              ("SAUeez", "SAU within EEZ all fleets", "Sea Around Us, landings taken inside the EEZ of each country by any fleet"),
              ("SAUeezDom", "SAU within EEZ own fleet", "Sea Around Us, landings taken inside the EEZ of each country by its own fleet")]
    wb = Workbook(); ws = wb.active; ws.title = "README"
    ws.append(["Table S1. Results by country of the segmented regressions of log10 fishing intensity on log10 GDP per capita, 1950-2019."]); ws["A1"].font = Font(bold=True)
    ws.append([]); ws.append(["Sheet", "Catch series"])
    for _, sh, desc in sheets:
        ws.append([sh, desc])
    ws.append([]); ws.append(["Column", "Description"])
    for _, lab_, desc in cols:
        ws.append([lab_, desc])
    ws.append([]); ws.append(["Notes"])
    for note in ("Each sheet lists the countries by group and then by name. Countries that were not fitted have empty result columns.",
                 "For countries without EKC support the breakpoint is the change point that fits best. These countries fail at least one of the four criteria of EKC support (most often the signs of the slopes).",
                 "Years (n) is smaller than the span between the first and the last year when years are missing.",
                 "Table S2, Table S6 and the main text refer to the supporting information document and to the article."):
        ws.append([note])
    ws.cell(ws.max_row - 4, 1).font = Font(bold=True)
    for rn in (3, 9):  # header rows of the two lists of the README sheet
        for c_ in ws[rn]:
            c_.font = Font(bold=True)
    ws.column_dimensions["A"].width = 30; ws.column_dimensions["B"].width = 120

    def tr(r):
        if r["status"] != "OK":
            return ""
        if r["EKC_ci"] == "1":
            return "EKC (supported)"
        b1, b2 = float(r["slope_pre"]), float(r["slope_post"])
        return "EKC-shaped*" if b1 > 0 and b2 < 0 else "Monotone increase" if b1 > 0 else "U-shape" if b2 > 0 else "Monotone decrease"

    def val(x):
        if x in ("NA", ""):
            return None
        try:
            return float(x) if re.fullmatch(r"-?[0-9.]+(e-?[0-9]+)?", x) else x
        except Exception:
            return x

    for src, sh, _ in sheets:
        w = wb.create_sheet(sh); w.append([c_[1] for c_ in cols])
        for c_ in w[1]:
            c_.font = Font(bold=True); c_.alignment = Alignment(wrap_text=True, vertical="bottom")
        rr = rd(os.path.join(BASE, "results", src, "country_results.csv"))
        mono_ = {r_["iso3"]: r_ for r_ in rd(os.path.join(BASE, "results", src, "income_monotonicity_by_country.csv"))}
        for r in sorted(rr, key=lambda x: (x["grp_UNCTAD"], name.get(x["iso3"], x["iso3"]))):
            r = dict(r); r["country"] = name.get(r["iso3"], r["iso3"]); r["trajectory"] = tr(r); r["income_source"] = "World Bank" if r["iso3"] in WB_INCOME else "PWT 10.01"
            r["rho_income_year"] = mono_.get(r["iso3"], {}).get("rho_income_year", ""); r["breakpoint_crossings"] = mono_.get(r["iso3"], {}).get("breakpoint_crossings", "")
            w.append([val(r.get(k_, "")) for k_, _, _ in cols])
        w.freeze_panes = "C2"; w.column_dimensions["B"].width = 26
        for i in range(3, len(cols) + 1):
            w.column_dimensions[w.cell(1, i).column_letter].width = 14
    wb.save(os.path.join(OUT, "Table_S1_country_results.xlsx"))


build_table_s1()
print("Table S1 ok")
