# A fake sample record as the catalog metadata returns it.
fake_sample <- function(uid = "11111111111111111111111111111111", id = "BLD-0001") {
  list(uid = uid, id = id, title = id, review_state = "to_be_verified",
       getClientUID = "cccccccccccccccccccccccccccccccc",
       getClientTitle = "Example Hospital", getClientID = "EXH",
       getContactUID = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
       getSampleTypeUID = "ssssssssssssssssssssssssssssssss",
       getSampleTypeTitle = "Blood",
       getSamplePointTitle = "Ward A",
       getPatientFullName = "Ada Lovelace",
       getMedicalRecordNumberValue = "MRN-1",
       getCNIC = "", getDistrict = "North", getProvince = "West",
       getDateSampled = "2026-01-02T00:00:00+00:00",
       getDateReceived = "2026-01-03T08:00:00+00:00",
       getDateVerified = NULL, getDatePublished = NULL,
       getDueDate = "2026-01-08T08:00:00+00:00",
       getSamplingDate = NULL, getTemplateTitle = "",
       getProfilesTitleStr = "", getBatchID = "",
       getClientSampleID = "", getProgress = 50L,
       getHazardous = FALSE, isMedicalRecordTemporary = FALSE,
       getCustomField = "custom value",
       allowedRolesAndUsers = list("Manager"), tags = list(),
       created = "2026-01-03T08:00:00+00:00",
       modified = "2026-01-03T09:00:00+00:00")
}

fake_analysis <- function(uid = "22222222222222222222222222222222") {
  list(uid = uid, parent_uid = "11111111111111111111111111111111",
       getRequestID = "BLD-0001", getKeyword = "gram_stain",
       getServiceUID = "vvvvvvvvvvvvvvvvvvvvvvvvvvvvvvvv",
       getResult = '["1"]',
       getResultOptions = list(
         list(ResultValue = 0L, ResultText = "negative"),
         list(ResultValue = 1L, ResultText = "positive")),
       getUnit = "", getResultCaptureDate = "2026-01-03T10:00:00+00:00",
       getSubmittedBy = "tester", getVerificators = "",
       getRetestOfUID = "", getRemarks = "", review_state = "to_be_verified",
       title = "Gram stain", getClientTitle = "Example Hospital",
       getSampleTypeUID = "ssssssssssssssssssssssssssssssss",
       getDateSampled = "2026-01-02T00:00:00+00:00",
       getDateReceived = "2026-01-03T08:00:00+00:00",
       getDueDate = "2026-01-08T08:00:00+00:00", getMethodTitle = "",
       created = "2026-01-03T08:00:00+00:00",
       modified = "2026-01-03T10:00:00+00:00")
}

fake_patient <- function() {
  list(uid = "pppppppppppppppppppppppppppppppp", id = "P000001",
       mrn = "MRN-1", title = "Ada Lovelace", firstname = "Ada",
       middlename = "", lastname = "Lovelace", sex = "f", gender = "f",
       birthdate = "1990-01-01T00:00:00+00:00", marital_status = "UNK",
       email = "ada@example.org", phone = "123",
       address = list(list(type = "physical", city = "London")),
       identifiers = list(), races = list(), ethnicities = list(),
       review_state = "active", created = "2026-01-01T00:00:00+00:00",
       modified = "2026-01-01T00:00:00+00:00")
}

