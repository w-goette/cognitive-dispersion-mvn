#!/usr/bin/env python3
"""Convert an EndNote library (.enl, SQLite) to BibTeX for Quarto/pandoc citeproc.

Usage:  python3 tools/endnote_to_bib.py path/to/ref.enl references.bib

* Citation keys are firstauthor + year + first content word of the title
  (e.g. delbene2026cognitive). Keys are stable as long as those fields don't change.
* Abbreviated journal names (EndNote/PubMed style) are expanded to full names
  through JOURNALS below, because APA 7 requires full journal titles.
* Group authors and a few known import errors are corrected in FIXES.
* Trashed records are skipped.
"""
import re, sqlite3, sys, unicodedata

JOURNALS = {
 "Neuropsychol Rev": "Neuropsychology Review",
 "Arch Clin Neuropsychol": "Archives of Clinical Neuropsychology",
 "Clin Neuropsychol": "The Clinical Neuropsychologist",
 "Clinical Neuropsychologist": "The Clinical Neuropsychologist",
 "Appl Neuropsychol Adult": "Applied Neuropsychology: Adult",
 "J Int Neuropsychol Soc": "Journal of the International Neuropsychological Society",
 "Psychol Assess": "Psychological Assessment",
 "J Clin Exp Neuropsychol": "Journal of Clinical and Experimental Neuropsychology",
 "Alzheimers Dement (Amst)": "Alzheimer's & Dementia: Diagnosis, Assessment & Disease Monitoring",
 "Alzheimers Dement": "Alzheimer's & Dementia",
 "Alzheimer Dis Assoc Disord": "Alzheimer Disease & Associated Disorders",
 "J Alzheimers Dis": "Journal of Alzheimer's Disease",
 "Cogn Neuropsychol": "Cognitive Neuropsychology",
 "Clin Psychol Rev": "Clinical Psychology Review",
 "J Neuropsychol": "Journal of Neuropsychology",
 "J Am Geriatr Soc": "Journal of the American Geriatrics Society",
 "Applied Statistics": "Journal of the Royal Statistical Society: Series C (Applied Statistics)",
}
# Replace whole author strings that EndNote imported incorrectly (group authors, particles, accents)
AUTHOR_FIXES = {
 "Consortium, A.": "{ANDI Consortium}",
 "Conference, P.": "{Conference Participants}",
 "Conference, Participants": "{Conference Participants}",
 "Andi Consortium": "{ANDI Consortium}",
 "de Vent, N. R.": "{de Vent}, N. R.",
 "Cima- Q. group": "{CIMA-Q Group}",
 "Epad Consortium": "{EPAD Consortium}",
 "group, Cima- Q.": "{CIMA-Q Group}",
 "group, CIMA-Q": "{CIMA-Q Group}",
 "Consortium, Epad": "{EPAD Consortium}",
 "group, C.-Q.": "{CIMA-Q Group}",
 "Consortium, E.": "{EPAD Consortium}",
 "Bene, V. A. D.": "Del Bene, V. A.",
 "Arce Renteria, M.": "Arce Rentería, M.",
 "Briceno, E. M.": "Briceño, E. M.",
 "Obregon, A. M.": "Obregón, A. M.",
 "Mejia-Arango, S.": "Mejía-Arango, S.",
}
# Readable keys where the automatic key would be ambiguous (matched on DOI or on the automatic key)
KEY_OVERRIDES = {
 "10.1111/j.1748-6653.2011.02022.x": "crawford2012wais",
 "10.1037/a0025652": "crawford2012rbans",
 "10.1037/a0023712": "crawford2011dkefs",
 "10.1093/arclin/acag034": "freilich2026change",
 "10.1080/13854046.2025.2547932": "freilich2026dispersion",
 "10.1080/13854046.2025.2608036": "desruisseaux2026specific",
 "10.1080/13854046.2026.2720521": "desruisseaux2026editorial",
 "10.1080/13854046.2025.2510332": "karr2026nihtoolbox",
 "10.1080/13854046.2026.2643454": "karr2026spanish",
 "10.1007/s11065-023-09596-1": "kiselica2024advances",
 "10.1093/arclin/acae005": "kiselica2024norms",
 "10.1080/02643290701290146": "crawford2007bayesian",
 "10.1037/0894-4105.21.4.419": "crawford2007lowscores",
 "10.1016/B978-0-444-62619-6.00011-2": "fama2014methods",
}
STOP = {"a","an","the","of","on","in","to","and","for","is","does","could","what","how","some"}

def clean_doi(d):
    d = d.strip()
    d = re.sub(r"^(https?://(dx\.)?doi\.org/|doi:?\s*)", "", d, flags=re.I)
    return d

def esc(s):
    return s.replace("&", r"\&").replace("%", r"\%").replace("#", r"\#")

# Proper nouns and test names that sentence-casing (APA) must not lowercase
PROPER = ["Alzheimer Disease Centers' Neuropsychological Test Battery", "European Prevention of Alzheimer's Dementia",
 "Montefiore Einstein Robust Geriatric Normative Project", "Longitudinal Aging Study in India-Diagnostic Assessment of Dementia",
 "American Academy of Clinical Neuropsychology", "Harmonized Cognitive Assessment Protocol", "Health and Retirement Study",
 "Mexican Cognitive Aging Ancillary Study", "Delis-Kaplan Executive Function System", "Auditory Verbal Learning Test",
 "Toolbox Cognition Battery", "Uniform Data Set 3.0 Neuropsychological Battery", "Uniform Data Set", "Halstead-Reitan Battery",
 "Cattell-Horn-Carroll", "Boston Naming Test", "Trail Making Test", "Category Fluency", "Mayo Normative Studies",
 "Deep South", "Alzheimer's", "Alzheimer", "Bayesian", "Spanish", "Mayo's", "Mayo", "Americans", "Lewy", "Mex-Cog"]
TITLE_FIXES = {"uniform data set 3.0 Neuropsychological Battery": "Uniform Data Set 3.0 Neuropsychological Battery",
               "\u03c7 2": "\u03c7\u00b2"}

def protect_title(t):
    for a, b in TITLE_FIXES.items():
        t = t.replace(a, b)
    for ph in PROPER:   # longest phrases first; skip text already inside a protected phrase
        t = re.sub(r"(?<![{\w])" + re.escape(ph) + r"(?![\w}])", "{" + ph + "}", t) if "{" + ph not in t and not re.search(r"\{[^}]*" + re.escape(ph), t) else t
    return _protect_acronyms(t)

def _protect_acronyms(t):
    # keep acronyms and proper nouns as typed (sentence case is applied by the CSL)
    out, depth = [], 0
    for piece in re.split(r"([{}])", t):          # only protect acronyms outside existing braces
        if piece == "{": depth += 1
        elif piece == "}": depth -= 1
        elif depth == 0:
            piece = re.sub(r"\b([A-Z][A-Za-z0-9]*[A-Z0-9][A-Za-z0-9-]*)\b", r"{\1}", piece)
        out.append(piece)
    return "".join(out)

def author_field(raw):
    names = [n.strip() for n in raw.split("\r") if n.strip()]
    out = []
    for n in names:
        n = AUTHOR_FIXES.get(n, n)
        if "," not in n and not n.startswith("{"):      # "Gregory G. Brown" -> "Brown, Gregory G."
            parts = n.split()
            n = parts[-1] + ", " + " ".join(parts[:-1])
        out.append(n)
    return " and ".join(out)

def key_for(r, used):
    first = r["author"].split("\r")[0] if r["author"] else r["secondary_author"].split("\r")[0]
    first = AUTHOR_FIXES.get(first.strip(), first.strip())
    last = first.split(",")[0] if "," in first else first.split()[-1]
    last = unicodedata.normalize("NFKD", last).encode("ascii", "ignore").decode()
    last = re.sub(r"[^A-Za-z]", "", last).lower()
    words = [w for w in re.findall(r"[A-Za-z]+", r["title"]) if w.lower() not in STOP]
    k = f"{last}{r['year']}{words[0].lower() if words else ''}"
    base, i = k, 2
    while k in used:
        k = f"{base}{i}"; i += 1
    used.add(k)
    return k

def main(enl, out):
    c = sqlite3.connect(f"file:{enl}?mode=ro", uri=True)
    c.row_factory = sqlite3.Row
    used, entries = set(), []
    for r in c.execute("select * from refs where trash_state = 0 order by author, year"):
        t = r["reference_type"]
        k = KEY_OVERRIDES.get(clean_doi(r["electronic_resource_number"])) or key_for(r, used)
        f = {}
        if t == 0:   # journal article
            typ = "article"
            f["author"] = author_field(r["author"])
            f["journal"] = JOURNALS.get(r["secondary_title"], r["secondary_title"])
            f["volume"] = re.sub(r"\s*Suppl.*$", "", r["volume"])
            f["number"] = r["number"]
            f["pages"] = r["pages"].replace("-", "--")
        elif t == 7:  # book section
            typ = "incollection"
            f["author"] = author_field(r["author"])
            f["editor"] = author_field(r["secondary_author"])
            f["booktitle"] = r["secondary_title"]
            f["volume"] = r["volume"]
            f["pages"] = r["pages"].replace("-", "--")
            f["publisher"] = r["publisher"]
        elif t == 9:  # edited book
            typ = "book"
            f["editor"] = author_field(r["author"] or r["secondary_author"])
            f["publisher"] = r["publisher"]; f["edition"] = re.sub(r"\D", "", r["edition"]) if r["edition"][:1].isdigit() and len(r["edition"]) < 5 else ""
        else:         # authored book
            typ = "book"
            f["author"] = author_field(r["author"])
            f["publisher"] = r["publisher"]
            f["edition"] = re.sub(r"\D", "", r["edition"]) if r["edition"][:1].isdigit() and len(r["edition"]) < 5 else ""
        title = re.sub(r"^Chapter \d+\s*-\s*", "", r["title"])
        f["title"] = "{" + protect_title(title) + "}" if False else protect_title(title)
        f["year"] = r["year"]
        doi = clean_doi(r["electronic_resource_number"])
        if doi.startswith("10."):
            f["doi"] = doi
        body = ",\n".join(f"  {name} = {{{esc(v) if name not in ('author','editor','title') else v}}}"
                          for name, v in f.items() if v)
        entries.append(f"@{typ}{{{k},\n{body}\n}}")
    open(out, "w", encoding="utf-8").write("\n\n".join(entries) + "\n")
    print(f"wrote {len(entries)} entries to {out}")

if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
