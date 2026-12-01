# A minimal but structurally real Define-XML 2.1 document: the namespace
# declarations, ItemGroupDef/ItemRef/ItemDef nesting and Description/
# TranslatedText labelling all match a genuine define.xml. Written to a
# tempfile per the package's own "nothing outside tempdir()" rule.
define_xml_fixture <- function(def_ns = "http://www.cdisc.org/ns/def/v2.1") {
  path <- tempfile(fileext = ".xml")
  writeLines(sprintf('<?xml version="1.0" encoding="UTF-8"?>
<ODM xmlns="http://www.cdisc.org/ns/odm/v1.3" xmlns:def="%s" def:DefineVersion="2.1.0">
  <Study OID="ST.1">
    <MetaDataVersion OID="MDV.1">
      <ItemGroupDef OID="IG.VS" Name="VS" Domain="VS" SASDatasetName="VS"
                    def:Class="FINDINGS" def:Structure="One record per vital sign">
        <Description><TranslatedText xml:lang="en">Vital Signs</TranslatedText></Description>
        <ItemRef ItemOID="IT.VS.USUBJID" Mandatory="Yes" OrderNumber="1" Role="Identifier"/>
        <ItemRef ItemOID="IT.VS.VSTESTCD" Mandatory="Yes" OrderNumber="2" Role="Topic" def:HasNoData="Yes"/>
      </ItemGroupDef>
      <ItemGroupDef OID="IG.SE" Name="SE" Domain="SE" SASDatasetName="SE" def:HasNoData="Yes">
        <Description><TranslatedText xml:lang="en">Subject Elements</TranslatedText></Description>
        <ItemRef ItemOID="IT.SE.USUBJID" Mandatory="Yes" OrderNumber="1" Role="Identifier"/>
      </ItemGroupDef>
      <ItemDef OID="IT.VS.USUBJID" Name="USUBJID" DataType="text" Length="8">
        <Description><TranslatedText xml:lang="en">Unique Subject Identifier</TranslatedText></Description>
      </ItemDef>
      <ItemDef OID="IT.VS.VSTESTCD" Name="VSTESTCD" DataType="text" Length="8">
        <Description><TranslatedText xml:lang="en">Vital Signs Test Short Name</TranslatedText></Description>
      </ItemDef>
      <ItemDef OID="IT.SE.USUBJID" Name="USUBJID" DataType="text" Length="8">
        <Description><TranslatedText xml:lang="en">Unique Subject Identifier</TranslatedText></Description>
      </ItemDef>
    </MetaDataVersion>
  </Study>
</ODM>', def_ns), path)
  path
}

test_that("read_define_xml extracts dataset-level metadata including HasNoData", {
  skip_if_not(define_xml_available(), "xml2 not installed")
  path <- define_xml_fixture()
  on.exit(unlink(path))

  d <- read_define_xml(path)
  expect_equal(nrow(d$datasets), 2)
  expect_equal(d$datasets$define_dataset_name, c("VS", "SE"))
  expect_equal(d$datasets$define_dataset_label, c("Vital Signs", "Subject Elements"))
  expect_equal(d$datasets$define_dataset_class[1], "FINDINGS")
  # def:HasNoData is absent on VS (so FALSE - the dataset is expected to
  # carry data) and "Yes" on SE.
  expect_equal(d$datasets$define_dataset_has_no_data, c(FALSE, TRUE))
})

test_that("read_define_xml joins ItemRef to ItemDef, keeping per-dataset ordering", {
  skip_if_not(define_xml_available(), "xml2 not installed")
  path <- define_xml_fixture()
  on.exit(unlink(path))

  d <- read_define_xml(path)
  vs <- d$variables[d$variables$define_dataset_name == "VS", ]
  expect_equal(vs$define_variable_name, c("USUBJID", "VSTESTCD"))
  expect_equal(vs$define_variable_label, c("Unique Subject Identifier", "Vital Signs Test Short Name"))
  expect_equal(vs$define_variable_role, c("Identifier", "Topic"))
  # HasNoData lives on ItemRef (per-dataset), not on the shared ItemDef.
  expect_equal(vs$define_variable_has_no_data, c(FALSE, TRUE))

  # The same ItemDef name reused by another dataset stays scoped to its
  # own ItemGroupDef rather than leaking across datasets.
  se <- d$variables[d$variables$define_dataset_name == "SE", ]
  expect_equal(se$define_variable_name, "USUBJID")
})

test_that("read_define_xml handles Define-XML 2.0 as well as 2.1", {
  skip_if_not(define_xml_available(), "xml2 not installed")
  # Namespaces are stripped rather than matched by URI, so the 2.0 `def`
  # namespace parses through the identical code path - which is what lets
  # one reader cover both versions instead of the reference engine's
  # version-detecting factory.
  path <- define_xml_fixture(def_ns = "http://www.cdisc.org/ns/def/v2.0")
  on.exit(unlink(path))

  d <- read_define_xml(path)
  expect_equal(d$datasets$define_dataset_name, c("VS", "SE"))
  expect_equal(d$datasets$define_dataset_has_no_data, c(FALSE, TRUE))
})

test_that("read_define_xml returns NULL rather than erroring on a missing or unparseable file", {
  expect_null(read_define_xml(NULL))
  expect_null(read_define_xml(file.path(tempdir(), "does-not-exist.xml")))

  skip_if_not(define_xml_available(), "xml2 not installed")
  bad <- tempfile(fileext = ".xml")
  on.exit(unlink(bad))
  writeLines("this is not xml <<<", bad)
  # NULL, but not quietly: a file that is there and cannot be read is a
  # different fact from no file, and the warning is what carries it.
  expect_warning(expect_null(read_define_xml(bad)), "not well-formed XML")
})

test_that("find_define_xml prefers a define*.xml over other XML in the directory", {
  dir <- tempfile("coreval_define_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))

  expect_null(find_define_xml(dir))

  file.create(file.path(dir, "annotated-crf.xml"))
  # A lone .xml is used as a fallback...
  expect_equal(basename(find_define_xml(dir)), "annotated-crf.xml")
  # ...but a conventionally-named define file wins once present.
  file.create(file.path(dir, "define_2_1.xml"))
  expect_equal(basename(find_define_xml(dir)), "define_2_1.xml")
})

test_that("build_variable_metadata_dataset joins define labels, preserving variable order", {
  skip_if_not(define_xml_available(), "xml2 not installed")
  path <- define_xml_fixture()
  on.exit(unlink(path))
  define <- read_define_xml(path)

  real <- list(
    data = data.table::data.table(USUBJID = "S1", VSTESTCD = "SYSBP", EXTRA = "x"),
    meta = data.table::data.table(
      variable = c("USUBJID", "VSTESTCD", "EXTRA"),
      label = c("Unique Subject Identifier", "WRONG LABEL", "Not in define"),
      type = c("Char", "Char", "Char")
    )
  )
  built <- build_variable_metadata_dataset(real, define, "VS")

  # Row order is the dataset's own variable order - that IS the Record
  # number a Variable Metadata Check reports against.
  expect_equal(built$data$variable_name, c("USUBJID", "VSTESTCD", "EXTRA"))
  expect_equal(
    built$data$define_variable_label,
    c("Unique Subject Identifier", "Vital Signs Test Short Name", NA_character_)
  )
  # A label disagreeing with define.xml is exactly what CORE-000507 flags.
  mismatch <- built$data$variable_label != built$data$define_variable_label
  expect_equal(mismatch, c(FALSE, TRUE, NA))
})

test_that("evaluate_rule refuses a define.xml rule when the study has no define.xml", {
  # Not a blanket refusal by rule type any more: with a define.xml present
  # the rule runs. Without one, refusing beats evaluating against absent
  # columns, which the "not a real column -> literal text" fallback would
  # turn into a fabricated finding for every variable.
  rule <- list(
    rule_type = "Variable Metadata Check against Define XML",
    check = list(all = list(list(
      name = "variable_label", operator = "not_equal_to", value = "define_variable_label"
    )))
  )
  study <- list(
    datasets = list(VS = list(
      data = data.table::data.table(USUBJID = "S1"),
      meta = data.table::data.table(variable = "USUBJID", label = "Unique Subject Identifier", type = "Char")
    )),
    define = NULL
  )
  expect_error(evaluate_rule(rule, study, "VS"), "define.xml", fixed = TRUE)
})

test_that("a rule referencing CDISC Library pseudo-columns is refused, not fabricated", {
  # `library_variable_role` and friends have no bundled data, so the
  # "not a real column -> literal text" fallback would make
  # `define_variable_role != "library_variable_role"` true for EVERY
  # variable, in the compliant and non-compliant case alike. Exactly 5
  # bundled rules reference a library_* pseudo-column (CORE-000398, 494,
  # 903, 1081, 1082); all must report as unevaluable rather than flagging
  # everything. The guard tests the BUILT dataset, so adding real Library
  # metadata as columns later disables it automatically.
  rule <- list(
    rule_type = "Variable Metadata Check",
    check = list(all = list(list(
      name = "variable_label", operator = "not_equal_to", value = "library_variable_label"
    )))
  )
  dataset <- list(data = data.table::data.table(variable_label = "Study Identifier"), meta = NULL)
  expect_error(
    assert_referenced_metadata_available(rule, dataset),
    "CDISC Library"
  )

  # Once the column is genuinely present, the guard stands aside.
  dataset$data$library_variable_label <- "Study Identifier"
  expect_silent(assert_referenced_metadata_available(rule, dataset))
})

test_that("library_* columns are omitted for a CUSTOM domain, but present for a known one", {
  # A custom domain (one no standard defines) has nothing to be judged
  # against: comparing its variables to the generic Model would flag every
  # sponsor-specific variable as the wrong type. The reference draws the
  # same distinction explicitly. Confirmed against CORE-001082, whose XY
  # fixture expects no findings at all.
  meta <- data.table::data.table(
    variable = c("STUDYID", "XYFOO"),
    label = c("Study Identifier", "Sponsor Thing"),
    type = c("Char", "Char")
  )
  real <- list(data = data.table::data.table(STUDYID = "S", XYFOO = "x"), meta = meta)
  study <- list(standard = list(product = "SDTMIG", version = "3-4"))

  custom <- build_variable_metadata_dataset(real, NULL, "XY", study)
  expect_false("library_variable_data_type" %in% names(custom$data))

  # A known domain gets the columns, and a variable the IG doesn't
  # enumerate still resolves through the SDTM Model.
  lb_meta <- data.table::data.table(
    variable = c("LBSEQ", "LBCHENDY"),
    label = c("Sequence Number", "Change End Study Day"),
    type = c("Num", "Num")
  )
  lb <- list(data = data.table::data.table(LBSEQ = 1, LBCHENDY = 2), meta = lb_meta)
  known <- build_variable_metadata_dataset(lb, NULL, "LB", study)
  expect_true("library_variable_data_type" %in% names(known$data))
  # LBSEQ from the IG, LBCHENDY from the Model's --CHENDY template.
  expect_equal(known$data$library_variable_data_type, c("Num", "Num"))
})

test_that("def:Origin is read, and is_collected follows the Define-XML version's spelling", {
  # Two bugs at once. (1) def:Origin keeps its namespace for XPath purposes
  # even after xml_ns_strip(), so a plain "./Origin" found nothing and every
  # variable's origin came back NA. (2) "collected on the CRF" is spelled
  # "Collected" in Define-XML 2.1 and "CRF" in 2.0; both are accepted, since
  # no version uses both and the other Origin types are shared.
  skip_if_not_installed("xml2")
  path <- tempfile(fileext = ".xml")
  on.exit(unlink(path), add = TRUE)
  writeLines(c(
    '<ODM xmlns="http://www.cdisc.org/ns/odm/v1.3" xmlns:def="http://www.cdisc.org/ns/def/v2.1">',
    '<Study><MetaDataVersion>',
    '<ItemGroupDef OID="IG.CM" Name="CM" Domain="CM" Repeating="Yes">',
    '<Description><TranslatedText>Con Meds</TranslatedText></Description>',
    '<ItemRef ItemOID="IT.CM.CMTRT" OrderNumber="1" Mandatory="Yes"/>',
    '<ItemRef ItemOID="IT.CM.CMSEQ" OrderNumber="2" Mandatory="Yes"/>',
    '<ItemRef ItemOID="IT.CM.CMDOSE" OrderNumber="3" Mandatory="No"/>',
    '</ItemGroupDef>',
    '<ItemDef OID="IT.CM.CMTRT" Name="CMTRT" DataType="text">',
    '<def:Origin Source="Investigator" Type="Protocol"/></ItemDef>',
    '<ItemDef OID="IT.CM.CMSEQ" Name="CMSEQ" DataType="integer">',
    '<def:Origin Type="Collected" Source="Investigator"/></ItemDef>',
    '<ItemDef OID="IT.CM.CMDOSE" Name="CMDOSE" DataType="float"/>',
    '</MetaDataVersion></Study></ODM>'
  ), path)

  define <- read_define_xml(path)
  v <- as.data.frame(define$variables)
  got <- function(name, col) v[[col]][v$define_variable_name == name]

  expect_equal(got("CMTRT", "define_variable_origin_type"), "Protocol")
  expect_false(got("CMTRT", "define_variable_is_collected"))
  expect_true(got("CMSEQ", "define_variable_is_collected"))
  # No def:Origin at all is not the same as declaring a non-collected one.
  expect_true(is.na(got("CMDOSE", "define_variable_is_collected")))
})

test_that("a variable's codelist C-code is read from the codelist it references", {
  skip_if_not_installed("xml2")
  path <- tempfile(fileext = ".xml")
  writeLines(c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<ODM xmlns="http://www.cdisc.org/ns/odm/v1.3"',
    '     xmlns:def="http://www.cdisc.org/ns/def/v2.0">',
    '<Study OID="S"><MetaDataVersion OID="MDV.1" Name="v1">',
    '<ItemGroupDef OID="IG.VS" Name="VS" Domain="VS" Repeating="Yes">',
    '<ItemRef ItemOID="IT.VS.VSORRESU" OrderNumber="1" Mandatory="No"/>',
    '<ItemRef ItemOID="IT.VS.VSTESTCD" OrderNumber="2" Mandatory="Yes"/>',
    '<ItemRef ItemOID="IT.VS.VSSEQ" OrderNumber="3" Mandatory="Yes"/>',
    '</ItemGroupDef>',
    '<ItemDef OID="IT.VS.VSORRESU" Name="VSORRESU" DataType="text">',
    '<CodeListRef CodeListOID="CL.VSRESU"/></ItemDef>',
    # References a codelist that carries no nci:ExtCodeID alias at all.
    '<ItemDef OID="IT.VS.VSTESTCD" Name="VSTESTCD" DataType="text">',
    '<CodeListRef CodeListOID="CL.NOALIAS"/></ItemDef>',
    # References no codelist.
    '<ItemDef OID="IT.VS.VSSEQ" Name="VSSEQ" DataType="integer"/>',
    '<CodeList OID="CL.VSRESU" Name="Units" DataType="text">',
    '<Alias Context="nci:ExtCodeID" Name="C66770"/>',
    # Each TERM carries an nci:ExtCodeID alias too. Matching descendants
    # instead of direct children would return this term's code, C25613,
    # in place of the codelist's.
    '<EnumeratedItem CodedValue="%">',
    '<Alias Context="nci:ExtCodeID" Name="C25613"/>',
    '</EnumeratedItem>',
    '</CodeList>',
    '<CodeList OID="CL.NOALIAS" Name="Sponsor list" DataType="text">',
    '<EnumeratedItem CodedValue="X"/>',
    '</CodeList>',
    '</MetaDataVersion></Study></ODM>'
  ), path)

  define <- read_define_xml(path)
  v <- as.data.frame(define$variables)
  ccode <- function(name) v$define_variable_ccode[v$define_variable_name == name]

  expect_equal(ccode("VSORRESU"), "C66770")
  # "" and not NA: the rules test `define_variable_ccode empty`, which has to
  # be TRUE for a variable the define declares no codelist for.
  expect_equal(ccode("VSTESTCD"), "")
  expect_equal(ccode("VSSEQ"), "")
})

test_that("a codelist's term codes are read, and are not the codelist's own code", {
  skip_if_not_installed("xml2")
  path <- tempfile(fileext = ".xml")
  writeLines(c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<ODM xmlns="http://www.cdisc.org/ns/odm/v1.3"',
    '     xmlns:def="http://www.cdisc.org/ns/def/v2.0">',
    '<Study OID="S"><MetaDataVersion OID="MDV.1" Name="v1">',
    '<ItemGroupDef OID="IG.CM" Name="CM" Domain="CM" Repeating="Yes">',
    '<ItemRef ItemOID="IT.CM.DOMAIN" OrderNumber="1" Mandatory="Yes"/>',
    '<ItemRef ItemOID="IT.CM.CMSEQ" OrderNumber="2" Mandatory="Yes"/>',
    '</ItemGroupDef>',
    '<ItemDef OID="IT.CM.DOMAIN" Name="DOMAIN" DataType="text">',
    '<CodeListRef CodeListOID="CL.DOMAIN_CM"/></ItemDef>',
    '<ItemDef OID="IT.CM.CMSEQ" Name="CMSEQ" DataType="integer"/>',
    # Both spellings of a term appear in real defines: CodeListItem carries a
    # Decode, EnumeratedItem does not. Both count, and the codelist's OWN
    # C-code (C66734, a direct child) must not be among the term codes.
    '<CodeList OID="CL.DOMAIN_CM" Name="Domain" DataType="text">',
    '<CodeListItem CodedValue="CM"><Decode>',
    '<TranslatedText xml:lang="en">Concomitant Medications</TranslatedText>',
    '</Decode><Alias Context="nci:ExtCodeID" Name="C49563"/></CodeListItem>',
    '<EnumeratedItem CodedValue="AE">',
    '<Alias Context="nci:ExtCodeID" Name="C49562"/></EnumeratedItem>',
    '<Alias Context="nci:ExtCodeID" Name="C66734"/>',
    '</CodeList>',
    '</MetaDataVersion></Study></ODM>'
  ), path)

  define <- read_define_xml(path)
  v <- as.data.frame(define$variables)
  codes <- v$define_variable_codelist_coded_codes[[which(v$define_variable_name == "DOMAIN")]]

  expect_setequal(codes, c("C49563", "C49562"))
  expect_false("C66734" %in% codes)
  # character(0), not NA: a variable with no codelist has an empty set, and
  # `empty` has to be TRUE for it.
  none <- v$define_variable_codelist_coded_codes[[which(v$define_variable_name == "CMSEQ")]]
  expect_identical(none, character(0))
})

test_that("the CT package a Define-XML 2.1 declares is read, and matches the standard", {
  skip_if_not_installed("xml2")
  path <- tempfile(fileext = ".xml")
  writeLines(c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<ODM xmlns="http://www.cdisc.org/ns/odm/v1.3"',
    '     xmlns:def="http://www.cdisc.org/ns/def/v2.1">',
    '<Study OID="S"><MetaDataVersion OID="MDV.1" Name="v1" def:DefineVersion="2.1.0">',
    '<def:Standards>',
    '<def:Standard OID="STD.1" Name="SDTMIG" Type="IG" Version="3.3"/>',
    # The DEFINE-XML set describes the define document, not the data, so it is
    # never the answer for an SDTM study.
    '<def:Standard OID="STD.4" Name="CDISC/NCI" Type="CT"',
    '  PublishingSet="DEFINE-XML" Version="2020-12-18"/>',
    '<def:Standard OID="STD.3" Name="CDISC/NCI" Type="CT"',
    '  PublishingSet="SDTM" Version="2020-12-18"/>',
    '</def:Standards>',
    '<ItemGroupDef OID="IG.CM" Name="CM" Domain="CM" Repeating="Yes">',
    '<ItemRef ItemOID="IT.CM.CMSEQ" OrderNumber="1" Mandatory="Yes"/>',
    '</ItemGroupDef>',
    '<ItemDef OID="IT.CM.CMSEQ" Name="CMSEQ" DataType="integer"/>',
    '</MetaDataVersion></Study></ODM>'
  ), path)

  define <- read_define_xml(path)
  expect_true("sdtmct-2020-12-18" %in% define$ct_standards$package)

  sdtm <- list(define = define, standard = list(product = "SDTMIG"))
  expect_identical(ct_package_from_define(sdtm), "sdtmct-2020-12-18")

  # A SEND study cites SEND terminology; this define declares none, so there is
  # nothing to read and guessing is refused.
  send <- list(define = define, standard = list(product = "SENDIG"))
  expect_null(ct_package_from_define(send))
})

test_that("a 1.0 rule accepts a term from any terminology release the define lists", {
  skip_if_not_installed("xml2")
  # SEX lost UNDIFFERENTIATED in sdtmct-2023-12-15. CORE 1.0 loads every CT
  # standard a 2.1 define lists and looks terms up in all of them, so with the
  # 2023-09-29 release listed too, CORE-002123 reports nothing.
  study_with <- function(versions) {
    dir <- tempfile("study_")
    dir.create(dir)
    haven::write_xpt(data.frame(STUDYID = "S", DOMAIN = "DM", USUBJID = c("1", "2"),
                                SEX = c("UNDIFFERENTIATED", "F")), file.path(dir, "dm.xpt"))
    writeLines(c(
      '<?xml version="1.0" encoding="UTF-8"?>',
      '<ODM xmlns="http://www.cdisc.org/ns/odm/v1.3" xmlns:def="http://www.cdisc.org/ns/def/v2.1">',
      '<Study OID="S"><MetaDataVersion OID="MDV.1" Name="v1" def:DefineVersion="2.1.0">',
      '<def:Standards>',
      '<def:Standard OID="STD.1" Name="SDTMIG" Type="IG" Version="3.2"/>',
      sprintf('<def:Standard OID="CT.%d" Name="CDISC/NCI" Type="CT" PublishingSet="SDTM" Version="%s"/>',
              seq_along(versions), versions),
      '</def:Standards>',
      '<ItemGroupDef OID="IG.DM" Name="DM" Domain="DM" Repeating="No">',
      '<ItemRef ItemOID="IT.DM.SEX" OrderNumber="1" Mandatory="Yes"/>',
      '</ItemGroupDef>',
      '<ItemDef OID="IT.DM.SEX" Name="SEX" DataType="text"/>',
      '</MetaDataVersion></Study></ODM>'
    ), file.path(dir, "define.xml"))
    dir
  }
  flagged <- function(versions) {
    dir <- study_with(versions)
    on.exit(unlink(dir, recursive = TRUE))
    res <- check_study(read_study(dir), standard = "SDTMIG", version = "3.2")
    unique(res$findings$USUBJID[res$findings$rule_id == "CORE-002123"])
  }
  expect_equal(flagged("2023-12-15"), "1")
  expect_length(flagged(c("2023-09-29", "2023-12-15")), 0)
})

test_that("a define.xml that is present but unreadable says so, and is not read as absent", {
  skip_if_not_installed("xml2")

  # No define.xml at all: silence. Nothing was supplied, nothing is wrong.
  expect_silent(expect_null(read_define_xml(NULL)))
  missing_file <- file.path(tempdir(), "no-such-define.xml")
  expect_silent(expect_null(read_define_xml(missing_file)))

  # Present but not well-formed. The warning has to name the file, because the
  # skip reasons downstream describe the parsed result and would otherwise send
  # someone to pass ct_package when their real problem is a truncated file.
  broken <- tempfile(fileext = ".xml")
  writeLines(c('<?xml version="1.0"?>', '<ODM><Study OID="S"><ItemGroupDef'), broken)
  expect_warning(out <- read_define_xml(broken), "not well-formed XML")
  expect_null(out)

  # Well-formed XML that describes no dataset is not a Define-XML either.
  not_define <- tempfile(fileext = ".xml")
  writeLines(c('<?xml version="1.0"?>', '<notdefine><a/></notdefine>'), not_define)
  expect_warning(out <- read_define_xml(not_define), "no ItemGroupDef")
  expect_null(out)
})

test_that("a Define-XML 1.0 is read with its labels and origins, not as blanks", {
  skip_if_not_installed("xml2")
  # 1.0 puts labels and origin in attributes. Read as 2.0, every label came
  # back blank and CORE-000507 reported every labelled variable.
  path <- tempfile(fileext = ".xml")
  on.exit(unlink(path))
  writeLines(c(
    '<ODM xmlns="http://www.cdisc.org/ns/odm/v1.2" xmlns:def="http://www.cdisc.org/ns/def/v1.0">',
    '<Study><MetaDataVersion def:DefineVersion="1.0.0">',
    '<ItemGroupDef OID="DM" Name="DM" def:Label="Demographics" def:Class="Special Purpose">',
    '<ItemRef ItemOID="DM.AGE" Mandatory="No"/></ItemGroupDef>',
    '<ItemDef OID="DM.AGE" Name="AGE" DataType="integer" Origin="CRF Page 2" def:Label="Age"/>',
    '</MetaDataVersion></Study></ODM>'
  ), path)
  def <- read_define_xml(path)
  expect_equal(def$datasets$define_dataset_label, "Demographics")
  expect_equal(def$datasets$define_dataset_class, "Special Purpose")
  age <- def$variables[def$variables$define_variable_name == "AGE", ]
  expect_equal(age$define_variable_label, "Age")
  expect_equal(age$define_variable_origin_type, "CRF")
})

test_that("a Define-XML 2.1 def:Class child element gives the dataset class", {
  skip_if_not_installed("xml2")
  path <- tempfile(fileext = ".xml")
  on.exit(unlink(path))
  writeLines(c(
    '<ODM xmlns="http://www.cdisc.org/ns/odm/v1.3" xmlns:def="http://www.cdisc.org/ns/def/v2.1">',
    '<Study><MetaDataVersion>',
    '<ItemGroupDef OID="IG.TA" Name="TA"><def:Class Name="TRIAL DESIGN"/></ItemGroupDef>',
    '</MetaDataVersion></Study></ODM>'
  ), path)
  expect_equal(read_define_xml(path)$datasets$define_dataset_class, "TRIAL DESIGN")
})

test_that("a dataset the define declares with data, but that is not there, is reported once", {
  skip_if_not_installed("xml2")
  # The rules asking this (FB6501 and nine more) marked the missing file as
  # NA, which `empty` does not count as blank, so none of them could fire.
  dir <- tempfile("coreval_defpres_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  haven::write_xpt(data.frame(STUDYID = "S", DOMAIN = "AE", USUBJID = "S-1", AESEQ = 1),
                   file.path(dir, "ae.xpt"))
  writeLines(c(
    '<ODM xmlns="http://www.cdisc.org/ns/odm/v1.3" xmlns:def="http://www.cdisc.org/ns/def/v2.1">',
    '<Study><MetaDataVersion>',
    '<ItemGroupDef OID="IG.AE" Name="AE" Domain="AE"/>',
    '<ItemGroupDef OID="IG.DS" Name="DS" Domain="DS"/>',
    '</MetaDataVersion></Study></ODM>'
  ), file.path(dir, "define.xml"))
  f <- check_study(dir, standard = "SENDIG")$findings
  hit <- f[f$rule_id == "FDA.SENDIG.FB6501", ]
  expect_equal(unique(hit$Dataset), "STUDY")
  expect_true(all(is.na(hit$Record)))
})

test_that("a folder with a define.xml and no datasets is checked against the define", {
  skip_if_not_installed("xml2")
  # It used to be refused for holding no datasets, so "the define says MI has
  # data and there is no MI" (FB6507) could never be asked before the data
  # existed.
  dir <- tempfile("coreval_defonly_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  writeLines(c(
    '<ODM xmlns="http://www.cdisc.org/ns/odm/v1.3" xmlns:def="http://www.cdisc.org/ns/def/v2.1">',
    '<Study><MetaDataVersion>',
    '<ItemGroupDef OID="IG.MI" Name="MI" Domain="MI"/>',
    '<ItemGroupDef OID="IG.MA" Name="MA" Domain="MA" def:HasNoData="Yes"/>',
    '</MetaDataVersion></Study></ODM>'
  ), file.path(dir, "define.xml"))
  result <- check_study(dir, standard = "SENDIG")
  expect_true("FDA.SENDIG.FB6507" %in% result$findings$rule_id)
  expect_false(any(grepl("FB6506", result$findings$rule_id)))  # MA declares no data
  expect_true(isTRUE(attr(result, "define_only")))
  expect_match(paste(capture.output(print(result)), collapse = "\n"), "define.xml and no datasets")
  # With neither datasets nor a define there is still nothing to check.
  empty <- tempfile("coreval_empty_")
  dir.create(empty)
  on.exit(unlink(empty, recursive = TRUE), add = TRUE)
  expect_error(check_study(empty, standard = "SDTMIG"), "no datasets found")
})

test_that("find_define_xml takes define.xml itself, says which of several it read, and finds a study-named define", {
  dir <- tempfile("coreval_defines_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  file.create(file.path(dir, c("define-old.xml", "define.xml")))
  # "define-old.xml" sorts first, and was taken without a word.
  expect_equal(basename(find_define_xml(dir)), "define.xml")
  unlink(file.path(dir, "define.xml"))
  file.create(file.path(dir, "define-new.xml"))
  expect_warning(find_define_xml(dir), "more than one define file")

  other <- tempfile("coreval_studydefine_")
  dir.create(other)
  on.exit(unlink(other, recursive = TRUE), add = TRUE)
  file.create(file.path(other, c("cdiscpilot01-define.xml", "annotated-crf.xml")))
  expect_equal(basename(find_define_xml(other)), "cdiscpilot01-define.xml")
})

test_that("a define with a prefixed ODM namespace is refused with the true reason", {
  skip_if_not_installed("xml2")
  f <- tempfile(fileext = ".xml")
  on.exit(unlink(f))
  writeLines(paste0('<?xml version="1.0"?><odm:ODM xmlns:odm="http://www.cdisc.org/ns/odm/v1.3">',
                    '<odm:Study><odm:MetaDataVersion><odm:ItemGroupDef OID="IG.DM" Name="DM"/>',
                    '</odm:MetaDataVersion></odm:Study></odm:ODM>'), f)
  expect_warning(read_define_xml(f), "namespace prefix")
})

test_that("CORE 1.0's define-item table carries the Model's variables and judges a custom domain by them", {
  # define_items_against_library() lists every variable the define or the
  # Library names, and for a general observation class or a domain the guide
  # does not define, the Library is the Model's class variables. CORE-001081
  # reports XDORRES, given role Topic, against the Model's Result Qualifier.
  study <- list(
    standard = list(product = "SDTMIG", version = "3-4"),
    define = list(variables = data.table::data.table(
      define_dataset_name = "XY", define_variable_name = c("XYTESTCD", "XYORRES"),
      define_variable_role = c("Topic", "Topic")
    )),
    datasets = list(XY = list(
      data = data.table::data.table(STUDYID = "S", DOMAIN = "XY", XYTESTCD = "A", XYORRES = "1"),
      meta = NULL
    ))
  )
  out <- core1_define_items_against_library(study, "XY")$data
  expect_equal(out$library_variable_role[out$define_variable_name %in% "XYORRES"], "Result Qualifier")
  expect_true("XYSEQ" %in% out$library_variable_name)
  key <- ifelse(is.na(out$define_variable_name), out$library_variable_name, out$define_variable_name)
  expect_identical(key, sort(key, method = "radix"))

  # With no class from the guide or a topic variable, 1.0 stops the rule.
  study$datasets$XY$data$XYTESTCD <- NULL
  expect_error(core1_define_items_against_library(study, "XY"), "no class")
})

test_that("a supplemental qualifier the define makes a key joins the parent's key sequence", {
  # get_dataset_key_sequence() reads a SUPP-- value-level item's KeySequence
  # into the parent's keys; CORE-002007 reports them.
  old <- .coreval_env$engine
  .coreval_env$engine <- "core1"
  on.exit(.coreval_env$engine <- old)
  ae <- list(data = data.table::data.table(
    STUDYID = "S", DOMAIN = "AE", USUBJID = c("1", "1"), AESEQ = c(1, 2), AEDECOD = c("X", "X")
  ), meta = NULL)
  supp <- list(data = data.table::data.table(
    STUDYID = "S", RDOMAIN = "AE", USUBJID = "1", IDVAR = "AESEQ", IDVARVAL = c("1", "2"),
    QNAM = "AETRTEM", QVAL = c("Y", "N")
  ), meta = NULL)
  study <- list(
    define = list(
      variables = data.table::data.table(
        define_dataset_name = "AE", define_variable_name = c("STUDYID", "USUBJID", "AEDECOD"),
        define_variable_key_sequence = 1:3
      ),
      vlm_keys = data.table::data.table(define_dataset_name = "SUPPAE", define_vlm_name = "AETRTEM",
                                        define_vlm_key_sequence = 4L)
    ),
    datasets = list(AE = ae, SUPPAE = supp)
  )
  out <- build_dataset_contents_against_define(ae, study, "AE")$data
  expect_equal(unique(out$define_dataset_key_sequence), "STUDYID,USUBJID,AEDECOD,AETRTEM")
  expect_equal(out$define_key_sequence_is_unique, c(TRUE, TRUE))
  # Without SUPPAE the key cannot be read, and 1.0's query fails there.
  study$datasets$SUPPAE <- NULL
  expect_error(build_dataset_contents_against_define(ae, study, "AE"), "AETRTEM")
})

test_that("for a CORE 1.0 rule a collection is contained only when every item is", {
  # CORE-000929 asks whether a codelist's codes are DOMAIN codes. A codelist
  # holding AE, DS and an unknown code has to be reported; any() answered
  # that it was contained and the rule found nothing.
  ctx <- list(target = list("C49562", c("C49562", "C49576"), c("C49562", "C99998"), character(0)),
              value = c("C49562", "C49576"), n = 4)
  old <- .coreval_env$engine
  on.exit(.coreval_env$engine <- old)
  .coreval_env$engine <- "core1"
  expect_equal(membership_check(ctx), c(TRUE, TRUE, FALSE, FALSE))
  .coreval_env$engine <- "cdisc"
  expect_equal(membership_check(ctx), c(TRUE, TRUE, TRUE, FALSE))
})

test_that("the terms a define adds to a codelist are read as CORE 1.0 reads them", {
  skip_if_not_installed("xml2")
  path <- tempfile(fileext = ".xml")
  writeLines(c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<ODM xmlns="http://www.cdisc.org/ns/odm/v1.3"',
    '     xmlns:def="http://www.cdisc.org/ns/def/v2.1">',
    '<Study OID="S"><MetaDataVersion OID="MDV.1" Name="v1">',
    '<ItemGroupDef OID="IG.DM" Name="DM" Domain="DM" Repeating="No"/>',
    '<CodeList OID="CL.NVTEST" Name="Nervous System Test" DataType="text">',
    '<EnumeratedItem CodedValue="Interpretation" def:ExtendedValue="Yes"/>',
    '<EnumeratedItem CodedValue="ATNR" def:ExtendedValue="Yes"/>',
    # A CDISC term, not an extension: left out.
    '<EnumeratedItem CodedValue="Asymmetric Tonic Neck Reflex"><Alias Context="nci:ExtCodeID" Name="C1"/></EnumeratedItem>',
    '<Alias Context="nci:ExtCodeID" Name="C116103"/>',
    '</CodeList>',
    '<CodeList OID="CL.OETESTCD" Name="Ophthalmic Exam Test Code" DataType="text">',
    '<CodeListItem CodedValue="INTP" def:ExtendedValue="Yes"><Decode><TranslatedText>x</TranslatedText></Decode></CodeListItem>',
    '<Alias Context="nci:ExtCodeID" Name="C117743"/>',
    '</CodeList>',
    # No Alias, so no C-code to compare against: left out, as there.
    '<CodeList OID="CL.SPONSOR" Name="Sponsor list" DataType="text">',
    '<EnumeratedItem CodedValue="X" def:ExtendedValue="Yes"/>',
    '</CodeList>',
    '</MetaDataVersion></Study></ODM>'
  ), path)

  ext <- read_define_xml(path)$extended_terms
  expect_equal(ext$value, c("Interpretation", "ATNR", "INTP"))
  expect_equal(ext$codelist, c("C116103", "C116103", "C117743"))
  expect_equal(unique(ext$name), c("Nervous System Test", "Ophthalmic Exam Test Code"))

  # Hand-checked against sdtmct-2024-09-27, the package CORE-002117's own case
  # names: ATNR is a SYNONYM of the NVTEST term "Asymmetric Tonic Neck Reflex",
  # INTP is already an OETESTCD submission value, Interpretation is neither.
  # CORE 1.0's engine reports exactly these two on that case.
  expect_equal(
    define_extended_terms_in_ct(ext, "sdtmct-2024-09-27"),
    c("Nervous System Test (C116103): ATNR", "Ophthalmic Exam Test Code (C117743): INTP")
  )
  # ATNR became a synonym after 2020: the 2020-12-18 package does not list it.
  expect_equal(
    define_extended_terms_in_ct(ext, "sdtmct-2020-12-18"),
    "Ophthalmic Exam Test Code (C117743): INTP"
  )
  # Case-sensitive by default, as the operation's case_sensitive is.
  lower <- ext
  lower$value <- tolower(lower$value)
  expect_length(define_extended_terms_in_ct(lower, "sdtmct-2024-09-27"), 0)
  expect_length(define_extended_terms_in_ct(lower, "sdtmct-2024-09-27", case_sensitive = FALSE), 2)
})

test_that("an extended term covering every part of a ';'-separated term is reported", {
  # No bundled extensible codelist has such a term, so the branch is shown on a
  # made-up one.
  old <- list(cl = .coreval_env$ct_codelists, syn = .coreval_env$ct_synonyms)
  on.exit({
    .coreval_env$ct_codelists <- old$cl
    .coreval_env$ct_synonyms <- old$syn
  })
  .coreval_env$ct_codelists <- data.frame(
    package = "sdtmct-x", codelist_code = "C9", codelist = "ORG", extensible = "True",
    term_values = "bacteria; bacteriophage\x1fVIRUS", term_codes = "C91\x1fC92",
    stringsAsFactors = FALSE
  )
  .coreval_env$ct_synonyms <- data.frame(
    package = "sdtmct-x", codelist_code = "C9", term_synonyms = "\x1fVirion; Viral agent",
    stringsAsFactors = FALSE
  )
  ext <- data.frame(name = "Organism", codelist = "C9",
                    value = c("bacteria", "bacteriophage;bacteria", "bacteria; fungus", "Viral agent", "VIRUS ", ""),
                    stringsAsFactors = FALSE)
  # The last two are not reported: the extended term is not trimmed, as there,
  # and an empty one is never compared.
  expect_setequal(
    define_extended_terms_in_ct(ext, "sdtmct-x"),
    c("Organism (C9): Viral agent", "Organism (C9): bacteria", "Organism (C9): bacteriophage;bacteria")
  )
})

test_that("CORE-002117 is refused rather than answered without a define or a terminology", {
  rule <- fixture_rule("CORE-002117")
  skip_if(is.null(rule))
  study <- one_dataset(list(STUDYID = "S1", DOMAIN = "DM", USUBJID = "1"), "DM")
  study$ct_package <- "sdtmct-2024-09-27"
  expect_error(evaluate_rule(rule, study, "DM"), "define.xml")
  study$define <- list(extended_terms = data.frame(name = character(0), codelist = character(0),
                                                    value = character(0)))
  study$ct_package <- NULL
  expect_error(evaluate_rule(rule, study, "DM"), "which version it follows")
})
