if (!file.exists("data/studentInfo_FFF.csv")) {
  info <- read.csv("data/studentInfo.csv")
  info_fff <- info[info$code_module == "FFF" & info$code_presentation == "2014J", ]
  write.csv(info_fff, "data/studentInfo_FFF.csv", row.names = FALSE)
  
  vle_clicks <- read.csv("data/studentVle.csv")
  vle_clicks_fff <- vle_clicks[vle_clicks$code_module == "FFF" & vle_clicks$code_presentation == "2014J", ]
  write.csv(vle_clicks_fff, "data/studentVle_FFF.csv", row.names = FALSE)
  
  vle <- read.csv("data/vle.csv")
  vle_fff <- vle[vle$code_module == "FFF" & vle$code_presentation == "2014J", ]
  write.csv(vle_fff, "data/vle_FFF.csv", row.names = FALSE)
  
  ass <- read.csv("data/assessments.csv")
  ass_fff <- ass[ass$code_module == "FFF" & ass$code_presentation == "2014J", ]
  write.csv(ass_fff, "data/assessments_FFF.csv", row.names = FALSE)
  
  st_ass <- read.csv("data/studentAssessment.csv")
  st_ass_fff <- st_ass[st_ass$id_assessment %in% ass_fff$id_assessment, ]
  write.csv(st_ass_fff, "data/studentAssessment_FFF.csv", row.names = FALSE)
}

