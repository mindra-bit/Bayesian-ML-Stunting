#!/usr/bin/env python3
import argparse
import copy
import os
import re
import tempfile
import zipfile
import xml.etree.ElementTree as ET

NS = {
    "w": "http://schemas.openxmlformats.org/wordprocessingml/2006/main",
    "m": "http://schemas.openxmlformats.org/officeDocument/2006/math",
}
W = "{%s}" % NS["w"]
M = "{%s}" % NS["m"]


def qname(tag):
    return f"{W}{tag}"


def mqname(tag):
    return f"{M}{tag}"


def get_text(paragraph):
    return "".join(t.text or "" for t in paragraph.findall(".//w:t", NS)).strip()


def ensure_pstyle(paragraph, style_id):
    ppr = paragraph.find("w:pPr", NS)
    if ppr is None:
        ppr = ET.Element(qname("pPr"))
        paragraph.insert(0, ppr)
    pstyle = ppr.find("w:pStyle", NS)
    if pstyle is None:
        pstyle = ET.Element(qname("pStyle"))
        ppr.insert(0, pstyle)
    pstyle.set(qname("val"), style_id)


def ensure_page_break_before(paragraph):
    ppr = paragraph.find("w:pPr", NS)
    if ppr is None:
        ppr = ET.Element(qname("pPr"))
        paragraph.insert(0, ppr)
    if ppr.find("w:pageBreakBefore", NS) is None:
        ET.SubElement(ppr, qname("pageBreakBefore"))


def ensure_spacing(paragraph, before=None, after=None, line=None):
    ppr = paragraph.find("w:pPr", NS)
    if ppr is None:
        ppr = ET.Element(qname("pPr"))
        paragraph.insert(0, ppr)
    spacing = ppr.find("w:spacing", NS)
    if spacing is None:
        spacing = ET.SubElement(ppr, qname("spacing"))
    if before is not None:
        spacing.set(qname("before"), str(before))
    if after is not None:
        spacing.set(qname("after"), str(after))
    if line is not None:
        spacing.set(qname("line"), str(line))


def ensure_keep_next(paragraph):
    ppr = paragraph.find("w:pPr", NS)
    if ppr is None:
        ppr = ET.Element(qname("pPr"))
        paragraph.insert(0, ppr)
    if ppr.find("w:keepNext", NS) is None:
        ET.SubElement(ppr, qname("keepNext"))


def ensure_tblstyle(table, style_id):
    tblpr = table.find("w:tblPr", NS)
    if tblpr is None:
        tblpr = ET.Element(qname("tblPr"))
        table.insert(0, tblpr)
    tblstyle = tblpr.find("w:tblStyle", NS)
    if tblstyle is None:
        tblstyle = ET.Element(qname("tblStyle"))
        tblpr.insert(0, tblstyle)
    tblstyle.set(qname("val"), style_id)


def clone_sectpr(sectpr):
    return copy.deepcopy(sectpr)


def ensure_sectpr(container):
    ppr = container.find("w:pPr", NS)
    if ppr is None:
        ppr = ET.Element(qname("pPr"))
        container.insert(0, ppr)
    sectpr = ppr.find("w:sectPr", NS)
    if sectpr is None:
        sectpr = ET.SubElement(ppr, qname("sectPr"))
    return sectpr


def set_section_type(sectpr, section_type="nextPage"):
    type_el = sectpr.find("w:type", NS)
    if type_el is None:
        type_el = ET.SubElement(sectpr, qname("type"))
    type_el.set(qname("val"), section_type)


def set_landscape(sectpr):
    pg_sz = sectpr.find("w:pgSz", NS)
    if pg_sz is None:
        pg_sz = ET.SubElement(sectpr, qname("pgSz"))
    width = pg_sz.get(qname("w"))
    height = pg_sz.get(qname("h"))
    if width and height:
        pg_sz.set(qname("w"), height)
        pg_sz.set(qname("h"), width)
    pg_sz.set(qname("orient"), "landscape")


def set_portrait(sectpr, reference=None):
    template = clone_sectpr(reference) if reference is not None else sectpr
    ref_pg = template.find("w:pgSz", NS)
    pg_sz = sectpr.find("w:pgSz", NS)
    if pg_sz is None:
        pg_sz = ET.SubElement(sectpr, qname("pgSz"))
    if ref_pg is not None:
        if ref_pg.get(qname("w")):
            pg_sz.set(qname("w"), ref_pg.get(qname("w")))
        if ref_pg.get(qname("h")):
            pg_sz.set(qname("h"), ref_pg.get(qname("h")))
    pg_sz.set(qname("orient"), "portrait")


def make_paragraph(text, style_id):
    p = ET.Element(qname("p"))
    ppr = ET.SubElement(p, qname("pPr"))
    pstyle = ET.SubElement(ppr, qname("pStyle"))
    pstyle.set(qname("val"), style_id)
    r = ET.SubElement(p, qname("r"))
    t = ET.SubElement(r, qname("t"))
    t.text = text
    return p


def make_section_break_paragraph(style_id, sectpr):
    p = make_paragraph("", style_id)
    ppr = p.find("w:pPr", NS)
    existing = ppr.find("w:sectPr", NS)
    if existing is not None:
        ppr.remove(existing)
    ppr.append(clone_sectpr(sectpr))
    return p


def set_paragraph_text(paragraph, text):
    ppr = paragraph.find(qname("pPr"))
    for child in list(paragraph):
        if child.tag != qname("pPr"):
            paragraph.remove(child)
    if ppr is None:
        ppr = ET.Element(qname("pPr"))
        paragraph.insert(0, ppr)
    r = ET.SubElement(paragraph, qname("r"))
    t = ET.SubElement(r, qname("t"))
    t.text = text


def normalize_heading_text(text):
    return re.sub(r"^(\d+(?:\.\d+)*)\s*(?=[A-Za-z])", r"\1 ", text)


def ensure_right_tab_stop(paragraph, pos=9000):
    ppr = paragraph.find("w:pPr", NS)
    if ppr is None:
        ppr = ET.Element(qname("pPr"))
        paragraph.insert(0, ppr)
    tabs = ppr.find("w:tabs", NS)
    if tabs is None:
        tabs = ET.SubElement(ppr, qname("tabs"))
    existing = None
    for tab in tabs.findall("w:tab", NS):
        if tab.get(qname("val")) == "right":
            existing = tab
            break
    if existing is None:
        existing = ET.SubElement(tabs, qname("tab"))
    existing.set(qname("val"), "right")
    existing.set(qname("pos"), str(pos))


def append_equation_number(paragraph, eq_no):
    if get_text(paragraph).endswith(f"({eq_no})"):
        return
    ensure_right_tab_stop(paragraph)
    r_tab = ET.SubElement(paragraph, qname("r"))
    ET.SubElement(r_tab, qname("tab"))
    r_txt = ET.SubElement(paragraph, qname("r"))
    t = ET.SubElement(r_txt, qname("t"))
    t.text = f"({eq_no})"


def patch_document_xml(xml_bytes, article_type):
    root = ET.fromstring(xml_bytes)
    body = root.find("w:body", NS)
    if body is None:
        return xml_bytes

    children = list(body)
    first_para_idx = next((i for i, child in enumerate(children) if child.tag == qname("p")), None)
    if article_type and first_para_idx is not None:
        first_para = children[first_para_idx]
        first_style = first_para.find("w:pPr/w:pStyle", NS)
        first_style_val = first_style.get(qname("val")) if first_style is not None else ""
        first_text = get_text(first_para)
        if first_style_val in {"Title", "MDPI12title"} and first_text != article_type:
            body.insert(first_para_idx, make_paragraph(article_type, "MDPI11articletype"))

    front_matter = True
    author_assigned = False

    style_map = {
        "Title": "MDPI12title",
        "Heading1": "MDPI21heading1",
        "Heading2": "MDPI22heading2",
        "Heading3": "MDPI23heading3",
        "TableCaption": "MDPI41tablecaption",
        "ImageCaption": "MDPI51figurecaption",
        "BodyText": "MDPI31text",
        "FirstParagraph": "MDPI32textnoindent",
        "Bibliography": "MDPI81references",
        "Compact": "MDPI31text",
    }

    for para in body.findall("w:p", NS):
        text = get_text(para)
        has_drawing = para.find(".//w:drawing", NS) is not None or para.find(".//w:pict", NS) is not None
        if has_drawing:
            ensure_pstyle(para, "MDPI52figure")
            ensure_spacing(para, before=60, after=80)
        if not text:
            continue
        pstyle = para.find("w:pPr/w:pStyle", NS)
        current_style = pstyle.get(qname("val")) if pstyle is not None else ""

        if front_matter:
            if current_style.startswith("Heading"):
                front_matter = False
            if text == "Abstract":
                ensure_pstyle(para, "MDPI17abstract")
                front_matter = False
                continue
            if not front_matter:
                target_style = style_map.get(current_style)
                if target_style:
                    ensure_pstyle(para, target_style)
                continue
            if current_style in {"Title", "MDPI12title"}:
                ensure_pstyle(para, "MDPI12title")
                ensure_spacing(para, before=0, after=120)
                continue
            if text.startswith("Keywords:"):
                ensure_pstyle(para, "MDPI18keywords")
                ensure_spacing(para, before=40, after=100)
                continue
            if current_style in {"FirstParagraph", "BodyText", "Author"}:
                if not author_assigned:
                    ensure_pstyle(para, "MDPI13authornames")
                    ensure_spacing(para, before=40, after=30)
                    author_assigned = True
                else:
                    ensure_pstyle(para, "MDPI16affiliation")
                    ensure_spacing(para, before=0, after=20)
                continue

        if text.startswith("Keywords:"):
            ensure_pstyle(para, "MDPI18keywords")
            continue

        target_style = style_map.get(current_style)
        if target_style:
            ensure_pstyle(para, target_style)

        updated_style = para.find("w:pPr/w:pStyle", NS)
        updated_style_val = updated_style.get(qname("val")) if updated_style is not None else current_style
        if updated_style_val in {"MDPI21heading1", "MDPI22heading2", "MDPI23heading3", "Heading4"}:
            normalized_text = normalize_heading_text(text)
            if normalized_text != text:
                set_paragraph_text(para, normalized_text)
            ensure_spacing(para, before=220, after=120)
            ensure_keep_next(para)
        elif updated_style_val == "MDPI17abstract":
            ensure_spacing(para, before=120, after=40)
            ensure_keep_next(para)
        elif updated_style_val == "MDPI18keywords":
            ensure_spacing(para, before=40, after=100)
        elif updated_style_val in {"MDPI15academiceditor", "MDPI14history", "MDPI72copyright", "MDPI16affiliation", "MDPI13authornames"}:
            ensure_spacing(para, before=0, after=20)
        elif updated_style_val == "MDPI51figurecaption":
            ensure_spacing(para, before=40, after=70)
        elif updated_style_val == "MDPI41tablecaption":
            ensure_spacing(para, before=60, after=40)
            ensure_keep_next(para)
        elif updated_style_val in {"MDPI31text", "MDPI32textnoindent"}:
            ensure_spacing(para, before=0, after=80)

    for tc_para in body.findall(".//w:tbl//w:tc//w:p", NS):
        ensure_pstyle(tc_para, "MDPI42tablebody")
        ensure_spacing(tc_para, before=0, after=0)

    for table in body.findall(".//w:tbl", NS):
        ensure_tblstyle(table, "MDPI41threelinetable")

    eq_no = 1
    for para in body.findall("w:p", NS):
        if any(child.tag == mqname("oMathPara") for child in list(para)):
            append_equation_number(para, eq_no)
            eq_no += 1

    return ET.tostring(root, encoding="utf-8", xml_declaration=True)


def apply_manuscript_front_matter(path):
    with zipfile.ZipFile(path, "r") as zin:
        root = ET.fromstring(zin.read("word/document.xml"))
    body = root.find("w:body", NS)
    if body is None:
        return
    paragraphs = [p for p in body.findall("w:p", NS)]
    text_paragraphs = [(p, get_text(p)) for p in paragraphs if get_text(p)]
    if not text_paragraphs:
        return
    abstract_idx = next((i for i, (_, txt) in enumerate(text_paragraphs) if txt == "Abstract"), None)
    if abstract_idx is None:
        return
    front = text_paragraphs[:abstract_idx]
    if len(front) < 5:
        return


def patch_docx(path, article_type, document_kind="manuscript"):
    with zipfile.ZipFile(path, "r") as zin:
        members = {name: zin.read(name) for name in zin.namelist()}
    if "word/document.xml" not in members:
        raise RuntimeError(f"word/document.xml not found in {path}")
    patched = patch_document_xml(members["word/document.xml"], article_type)
    root = ET.fromstring(patched)
    body = root.find("w:body", NS)
    if body is not None and document_kind == "manuscript":
        paragraphs = [p for p in body.findall("w:p", NS)]
        text_paragraphs = [(p, get_text(p)) for p in paragraphs if get_text(p)]
        abstract_pos = next((i for i, (_, txt) in enumerate(text_paragraphs) if txt == "Abstract"), None)
        if abstract_pos is not None and abstract_pos >= 5:
            front = text_paragraphs[:abstract_pos]
            # Expected order after initial style pass:
            # article type, title, authors, aff1, aff2, corr
            fixed_text = {
                2: "I Gede Nyoman Mindra Jaya 1*, Bertho Tantular 1, Sinta Septi Pangastuti 1, Cece Mulyadi 2, and Kiki Amelia 1",
                3: "1 Department of Statistics, Universitas Padjadjaran, Sumedang 45363, Indonesia; sinta.septi@unpad.ac.id",
                4: "2 Department of Sociology, Universitas Padjadjaran, Sumedang 45363, Indonesia",
                5: "* Correspondence: mindra@unpad.ac.id"
            }
            for idx, text in fixed_text.items():
                if idx < len(front):
                    set_paragraph_text(front[idx][0], text)
            insert_after = front[5][0] if len(front) > 5 else front[-1][0]
            body_children = list(body)
            insert_idx = body_children.index(insert_after) + 1
            extras = [
                make_paragraph("Academic Editor: to be inserted at submission", "MDPI15academiceditor"),
                make_paragraph("Received: --; Revised: --; Accepted: --; Published: --", "MDPI14history"),
                make_paragraph("Copyright: © 2026 by the authors. Submitted for possible open access publication under the terms and conditions of the Creative Commons Attribution (CC BY) license.", "MDPI72copyright")
            ]
            existing_front_text = {txt for _, txt in front}
            for extra in extras:
                extra_text = get_text(extra)
                if extra_text and extra_text in existing_front_text:
                    continue
                body.insert(insert_idx, extra)
                insert_idx += 1
        body_children = list(body)
        final_sectpr = body.find("w:sectPr", NS)
        if final_sectpr is not None:
            portrait_template = clone_sectpr(final_sectpr)
            set_portrait(portrait_template, reference=portrait_template)
            landscape_template = clone_sectpr(final_sectpr)
            set_landscape(landscape_template)
            set_section_type(portrait_template, "nextPage")
            set_section_type(landscape_template, "nextPage")

            wide_figures = set()
            wide_tables = {"Table 30.", "Table 33."}

            # Figure blocks: insert portrait break before the figure drawing and end the landscape section on the caption.
            for idx in range(len(body_children) - 1, -1, -1):
                child = body_children[idx]
                if child.tag != qname("p"):
                    continue
                text = get_text(child)
                if not any(text.startswith(label) for label in wide_figures):
                    continue
                start_idx = idx
                for back in range(idx - 1, -1, -1):
                    candidate = body_children[back]
                    if candidate.tag == qname("p") and (candidate.find(".//w:drawing", NS) is not None or candidate.find(".//w:pict", NS) is not None):
                        start_idx = back
                        break
                body.insert(start_idx, make_section_break_paragraph("MDPI31text", portrait_template))
                caption_sectpr = ensure_sectpr(child)
                for existing in list(caption_sectpr):
                    caption_sectpr.remove(existing)
                caption_sectpr.extend(list(clone_sectpr(landscape_template)))

            body_children = list(body)

            # Table blocks: start landscape before caption and end with a blank paragraph after the table.
            for idx in range(len(body_children) - 1, -1, -1):
                child = body_children[idx]
                if child.tag != qname("p"):
                    continue
                text = get_text(child)
                if not any(text.startswith(label) for label in wide_tables):
                    continue
                table_idx = None
                for forward in range(idx + 1, len(body_children)):
                    if body_children[forward].tag == qname("tbl"):
                        table_idx = forward
                        break
                    if body_children[forward].tag == qname("p") and get_text(body_children[forward]):
                        break
                body.insert(idx, make_section_break_paragraph("MDPI31text", portrait_template))
                if table_idx is not None:
                    landscape_end = make_section_break_paragraph("MDPI31text", landscape_template)
                    body.insert(table_idx + 2, landscape_end)
        patched = ET.tostring(root, encoding="utf-8", xml_declaration=True)
    members["word/document.xml"] = patched

    fd, tmp_path = tempfile.mkstemp(suffix=".docx", prefix="mdpi_patch_")
    os.close(fd)
    try:
        with zipfile.ZipFile(tmp_path, "w", compression=zipfile.ZIP_DEFLATED) as zout:
            for name, data in members.items():
                zout.writestr(name, data)
        os.replace(tmp_path, path)
    finally:
        if os.path.exists(tmp_path):
            os.remove(tmp_path)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("docx_path")
    parser.add_argument("--article-type", default="Research Article")
    parser.add_argument("--document-kind", choices=["manuscript", "brief"], default="manuscript")
    args = parser.parse_args()
    article_type = args.article_type.replace("_", " ")
    patch_docx(args.docx_path, article_type, args.document_kind)


if __name__ == "__main__":
    main()
