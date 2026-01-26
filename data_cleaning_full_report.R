# 최종 수정일 : 20250203
# 목적 : 생식형질(T1~T5) 평가를 위한 데이터 생성
# 분석자 : Mahboob Alam
# 특이사항 : 육종가 추정을 위해 수정이 필요하거나 중요한 부분은 '★★★'으로 표시함

library(dplyr)
library(lubridate)
library(stringr)
library(arrow)
library(tidylog)
library(data.table)
options(scipen=9999)

setwd("./")




message("Read heifer data")
REPRO_20230505_hco <- read_feather(file="REPRO_20220802.dat.feather")
nrow(REPRO_20230505_hco) #998935

message("Read cow data")
REPRO_20230505_cow <- read_feather(file="REPRO_20220801.dat.feather")
nrow(REPRO_20230505_cow) #7070053

message("Aggregate heifer and cow data")
REPRO_20230505 <- rbind(REPRO_20230505_hco, REPRO_20230505_cow)
nrow(REPRO_20230505) #7070053
rm(REPRO_20230505_hco, REPRO_20230505_cow)

setDT(REPRO_20230505)

# dput(names(REPRO_20230505))
message("Keep essential columns")
keeplist <- c("COWID", "REGNO", "BIRTHDAY", 
  "FARMID", "PARI", "BUNDATE", "ISDATEISDATE", "semencode", "s_regno", 
  "INSNO", "GONGDNO", "TINTDAY", "CUMMILK")
REPRO_20230505 <- REPRO_20230505[,..keeplist]

message("Filter out excess parity records")
REPRO_20230505<- REPRO_20230505[PARI <= 4,]
nrow(REPRO_20230505) #6365802

save_animal <- function(df, cols, path=NULL, msg=NULL){
    setDT(df)
    df2 <- df[,..cols]
    cat("===== ", msg, " =====", file = path, collapse="\n")
    fwrite(df2, file = path, append = TRUE, col.names = TRUE)
    #print(df2)
}

message("Remove Incorrect BIRTHDAY")
{
    tmp <- REPRO_20230505[str_length(BIRTHDAY) == 7]
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "BIRTHDAY"), 
                path="errors/01_birthday_7.txt", 
                msg="BIRTHDAY: 7 digits")
}
REPRO_20230505 <- REPRO_20230505[str_length(BIRTHDAY) != 7]
nrow(REPRO_20230505) # 6365798

message("수정일 없는 데이터 삭제")
{
    tmp <- REPRO_20230505[is.na(ISDATEISDATE)]
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "INSNO", "ISDATEISDATE"), 
                path="errors/02_ISDATEISDATE.NA.txt", 
                msg=paste("ISDATEISDATE=NA =====  N=", nrow(tmp))
    )
}    

REPRO_20230505 <- REPRO_20230505[!is.na(ISDATEISDATE),]             
nrow(REPRO_20230505) # 5656915

message("수정일 길이가 6, 7, 1인 경우 삭제")
`%ni%` <- Negate(`%in%`)

{
    tmp <- REPRO_20230505[str_length(ISDATEISDATE) %in% c(1, 6, 7)]
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "INSNO", "ISDATEISDATE"), 
                path="errors/03_ISDATEISDATE.167.txt", 
                msg=paste("ISDATEISDATE=1/6/7 =====  N=", nrow(tmp))
    )
}

REPRO_20230505 <- REPRO_20230505[str_length(ISDATEISDATE) %ni% c(1, 6, 7)]    
nrow(REPRO_20230505) # 5656904

message("Proper Date formatting...")
cols <- c("BIRTHDAY", "ISDATEISDATE", "BUNDATE")
REPRO_20230505[, (cols) := lapply(.SD, ymd), .SDcols = cols]

REPRO_20230505

REPRO_20230505$BIRTHDAY <- ymd(REPRO_20230505$BIRTHDAY)    
REPRO_20230505$ISDATEISDATE <- ymd(REPRO_20230505$ISDATEISDATE)
REPRO_20230505$BUNDATE <- ymd(REPRO_20230505$BUNDATE)

message("데이터 정렬 & 등록번호 결측값 제거")
REPRO_20230505 <- REPRO_20230505 %>% arrange(COWID, PARI, INSNO)   
{
    tmp <- REPRO_20230505 %>% filter(is.na(REGNO))
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI"), 
                path="errors/04_REGNO.NA.txt", 
                msg=paste("REGNO=NA =====  N=", nrow(tmp))
    )
}

REPRO_20230505 <- REPRO_20230505 %>% filter(!is.na(REGNO))
nrow(REPRO_20230505) # --5572302

message("누적착유량, 분만간격, 공태일수 음수 제거")
{
    tmp <- REPRO_20230505 %>% filter(CUMMILK < 0 | is.na(CUMMILK))
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "CUMMILK"), 
                path="errors/05_CUMMILK.LT0.txt", 
                msg=paste("CUMMILK<0 =====  N=", nrow(tmp))
    )
}

REPRO_20230505 <- REPRO_20230505 %>% filter(CUMMILK >= 0)    
nrow(REPRO_20230505) # -- 5572296

message("TINTDAY filter")
{
    tmp <- REPRO_20230505 %>% filter(TINTDAY < 0 | is.na(TINTDAY))
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "TINTDAY"), 
                path="errors/06_TINTDAY.LT0.txt", 
                msg=paste("TINTDAY=NA =====  N=", nrow(tmp))
    )
}

REPRO_20230505 <- REPRO_20230505 %>% filter(TINTDAY >= 0)
nrow(REPRO_20230505) # -- 5572233

message("GONGDNO filter")
{
    tmp <- REPRO_20230505 %>% filter(GONGDNO<0 | is.na(GONGDNO))
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "GONGDNO"), 
                path="errors/07_GONGDNO.LT0.txt", 
                msg=paste("GONGDNO<0/NA =====  N=", nrow(tmp))
    )
}

# nrow(REPRO_20230505) # 5572233
# t1 <- REPRO_20230505 %>% filter(GONGDNO < 0L) # 0
# nrow(t1)
# t2 <- REPRO_20230505 %>% filter(GONGDNO >= 0L) # 5543567
# nrow(t2)
# nrow(REPRO_20230505)-nrow(t2)  # 28666

REPRO_20230505 <- REPRO_20230505 %>% filter(GONGDNO >= 0)
nrow(REPRO_20230505) # --5543567

message("수정일령 계산")
REPRO_20230505 <- REPRO_20230505 %>% 
    mutate(AGE = as.numeric(ISDATEISDATE - BIRTHDAY))   
nrow(REPRO_20230505)  # 5,543,567

message("Heifer insemination age filter. Accept if 250-750d")
{
    tmp <- REPRO_20230505 %>% filter(PARI == 0 & (AGE < 250 | AGE > 750))
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "AGE"), 
                path="errors/08_HeiferAGE.LT250_GT750.txt", 
                msg=paste("PARI == 0 & AGE>= 250 & AGE <=750 =====  N=", nrow(tmp))
    )
}

REPRO_20230505 <- REPRO_20230505 %>%
    filter(AGE >= 250 & AGE <= 750 | PARI != 0)    

nrow(REPRO_20230505) #--5,478,975

message("Cow insemination age filter. Accept if >450d")
{
    tmp <- REPRO_20230505 %>% filter(PARI > 0 & AGE <= 450)
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "AGE"), 
                path="errors/09_CowAGE.LT250_GT750.txt", 
                msg=paste("PARI == 0 & AGE <= 450 =====  N=", nrow(tmp))
    )
}

REPRO_20230505 <- REPRO_20230505 %>%
    filter(AGE > 450 | PARI == 0)                  
nrow(REPRO_20230505) #--5,478,674


message("수정일, 수정월, 출생연도, 출생월 추출 후 계절효과 생성")
REPRO_20230505 <- REPRO_20230505 %>% 
    mutate(ISyear = as.numeric(substr(ISDATEISDATE, 1, 4))) %>% 
    mutate(ISmonth = as.numeric(substr(REPRO_20230505$ISDATEISDATE, 6, 7))) %>% 
    mutate(ISseason = ifelse(ISmonth>2 & ISmonth<6, 2, ifelse(ISmonth>5 & ISmonth<9, 3, ifelse(ISmonth>8 & ISmonth<12, 4, 1)))) %>% 
    mutate(BRyear = as.numeric(substr(BIRTHDAY, 1, 4))) %>% 
    mutate(BRmonth = as.numeric(substr(REPRO_20230505$BIRTHDAY, 6, 7))) %>% 
    mutate(BRseason = ifelse(BRmonth>2 & BRmonth<6, 2, ifelse(BRmonth>5 & BRmonth<9, 3, ifelse(BRmonth>8 & BRmonth<12, 4, 1))))
nrow(REPRO_20230505) #

message("수정일 기준 HYS 생성")
REPRO_20230505 <- REPRO_20230505 %>% 
    mutate(HYS = ifelse(!is.na(ISyear), paste0(FARMID, ISyear, ISseason), NA))
nrow(REPRO_20230505) # 5478674

message("수정일 HY 생성")
REPRO_20230505 <- REPRO_20230505 %>% 
    mutate(HY = ifelse(!is.na(ISyear), paste0(FARMID, ISyear), NA))
nrow(REPRO_20230505) # 5478674

message("출생일 기준 HYS, HY 생성")
REPRO_20230505 <- REPRO_20230505 %>% 
    mutate(BHYS = ifelse(!is.na(BRyear), paste0(FARMID, BRyear, BRseason), NA))
nrow(REPRO_20230505) # 5478674

message("출생일 기준 HY 생성")
REPRO_20230505 <- REPRO_20230505 %>% 
    mutate(BHY = ifelse(!is.na(BRyear), paste0(FARMID, BRyear), NA))
nrow(REPRO_20230505) # 5478674

# write_feather(REPRO_20230505, "REPRO_20230505_QC1.feather", compression = "uncompressed")
# REPRO_20230505 <- read_feather("REPRO_20230505_QC1.feather")

message("# 산차 등록번호 합쳐서 IDPARI 생성")
REPRO_20230505 <- REPRO_20230505 %>%
    mutate(IDPARI = paste0(COWID, PARI))    
nrow(REPRO_20230505) # 5478674


COWID <- REPRO_20230505$COWID
PARI <- REPRO_20230505$PARI
BUNDATE <- REPRO_20230505$BUNDATE
REPRO_BUN <- data.frame(COWID, PARI, BUNDATE)

message("# COWID, PARI, BUNDATE 추출 후 저장 ")
REPRO_BUN <- unique(REPRO_BUN) 
nrow(REPRO_BUN) # 2538366

message("# 산차 '-1' 조정")
REPRO_BUN$PARI <- REPRO_BUN$PARI - 1    
names(REPRO_BUN)[3] <- "BUNDATE_next"

message("Add next calving date to dataset")
REPRO_20230505 <- left_join(REPRO_20230505, REPRO_BUN, by = c('COWID' = 'COWID', 'PARI' = 'PARI'))
nrow(REPRO_20230505)  # 5478674

# write_feather(REPRO_20230505, "REPRO_20230505_QC2.feather", compression = "uncompressed")
# REPRO_20230505 <- read_feather("REPRO_20230505_QC2.feather")

message("Calculate proximity to 280 days (positive/negative)")
REPRO_20230505 <- REPRO_20230505 %>%     
    mutate(GL = as.numeric(BUNDATE_next - ISDATEISDATE), 
           GL_280 = ifelse(GL-280>0, GL-280, 280-GL))

message("Calculate minimum GL_280 value")
REPRO_ISCHECK <- REPRO_20230505 %>% 
    group_by(COWID, PARI) %>% 
    summarise(min_GL = min(GL_280), .groups = 'drop')

#is_grouped_df(REPRO_ISCHECK)
#is.data.frame(REPRO_ISCHECK)

message("# 임신기간의 최솟값 확인")
REPRO_20230505 <- left_join(REPRO_20230505, REPRO_ISCHECK, 
                            by = c('COWID' = 'COWID', 'PARI' = 'PARI'))
nrow(REPRO_20230505)

ISCHECK <- 0
names(REPRO_20230505)
names(ISCHECK)

REPRO_20230505 <- bind_cols(REPRO_20230505, tibble(ISCHECK=0))
names(REPRO_20230505)

message("Flag records where min_GL is GL_280, for later removal")
REPRO_20230505 <- REPRO_20230505 %>% 
    mutate(ISCHECK = ifelse(min_GL == GL_280, 1, 0))
nrow(REPRO_20230505)  # 5478674

message("인공수정월이 0보다 큰 행만 유지")
message("Cow insemination age filter. Accept if >450d")
{
    tmp <- REPRO_20230505 %>% filter(INSNO<=0)
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "INSNO"), 
                path="errors/10_INSNO.LE0.txt", 
                msg=paste("INSNO<=0 =====  N=", nrow(tmp))
    )
}
REPRO_20230505 <- REPRO_20230505 %>% filter(INSNO>0)    
nrow(REPRO_20230505) # 5478624

message("수정횟수가 모두 1인 농가 제거 ")
{
    tmp <- REPRO_20230505 %>%    
        group_by(FARMID) %>% 
        filter(all(INSNO == 1)) %>% 
        ungroup()
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "FARMID", "INSNO"), 
                path="errors/11_FARMID_INSN0.EQ1.csv", 
                msg=paste("FARMID_INSNO==1 =====  N=", nrow(tmp))
    )
}

REPRO_20230505 <- REPRO_20230505 %>%    
    group_by(FARMID) %>% 
    filter(!all(INSNO == 1)) %>% 
    ungroup()
nrow(REPRO_20230505) # 5477141

message("첫 번째 수정횟수가 1인 데이터만 남기기 ")
{
    tmp <- REPRO_20230505 %>%    
        group_by(COWID, PARI) %>% 
        filter(!(first(INSNO) == 1))
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "FARMID", "INSNO"), 
                path="errors/12_FARMID_FIRST_INSN0.NE1.csv", 
                msg=paste("(FARMID_INSNO!=1) =====  N=", nrow(tmp))
    )
}
5475384-5477141

REPRO_20230505 <- REPRO_20230505 %>%    
    group_by(COWID, PARI) %>% 
    filter(first(INSNO) == 1)
nrow(REPRO_20230505) # 5475384

REPRO_20230505 <- ungroup(REPRO_20230505)
nrow(REPRO_20230505) # 5475384

message("#Split heifer and cow records for next steps")
REPRO_20230505_hco <- REPRO_20230505 %>% filter(PARI == 0)    # 649898
REPRO_20230505_cow <- REPRO_20230505 %>% filter(PARI != 0)    # 4825486
nrow(REPRO_20230505_hco) # 649898
nrow(REPRO_20230505_cow) # 4825486


# write_feather(REPRO_20230505_hco, "REPRO_20230505_hco.feather", compression = "uncompressed")
# write_feather(REPRO_20230505_cow, "REPRO_20230505_cow.feather", compression = "uncompressed")
# rm(list = ls())

# HeiferDataSet 1 ##############################################################

# REPRO_20230505_hco <- read_feather("REPRO_20230505_hco.feather")
# nrow(REPRO_20230505_hco) # 649898

message("Finding maxINSNO rows for each heifer")
k <- REPRO_20230505_hco %>%    # 수정횟수 오류 확인 
    group_by(COWID) %>% 
    summarise(n = n(), maxINSNO = max(INSNO)) %>% 
    filter(n == maxINSNO) %>% 
    arrange(COWID)

k <- k[,-2]
# is_grouped_df(k)
# is.data.frame(k)
# k <- as.data.frame(k)

message("Merge maxINSNO with data per Heifer")
REPRO_20230505_hco <- left_join(REPRO_20230505_hco, k, by = "COWID")

message("Count Heifer records per FARMID")
k2 <- REPRO_20230505_hco %>% 
    group_by(FARMID) %>% 
    summarise(n = n(), .groups = 'drop')

message("Count Heifer records with only 1 insemination in each FARMID")
k3 <-
    REPRO_20230505_hco[which(REPRO_20230505_hco$maxINSNO == 1), ] %>% 
    group_by(FARMID) %>% 
    summarise(n = n(), .groups = 'drop')

message("Aggregate heifer related flags to main data")
k4 <-
    left_join(k2, k3, by = "FARMID") %>% 
    filter(n.x == n.y) %>% 
    arrange(desc(n.x)) %>% 
    mutate(ISerror = 1)

head(k4)
k4 <- k4[, -c(2, 3)]


REPRO_20230505_hco <- left_join(REPRO_20230505_hco, k4, by = "FARMID")
nrow(REPRO_20230505_hco)  # 649898

message("Remove ISerror flagged records")
{
    tmp <- REPRO_20230505_hco %>% filter(!is.na(ISerror)) 
       
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "FARMID", "INSNO", "ISerror"), 
                path="errors/13_ISerror.NE1.csv", 
                msg=paste("(!is.na(ISerror)) =====  N=", nrow(tmp))
    )
}
REPRO_20230505_hco <- REPRO_20230505_hco %>% 
    filter(is.na(ISerror))
nrow(REPRO_20230505_hco)  # 647831

message("Remove ISerror column")
REPRO_20230505_hco <- REPRO_20230505_hco[, -which(names(REPRO_20230505_hco) == "ISerror")]
nrow(REPRO_20230505_hco) # 647831

message("수정횟수 오류 확인 완료")
{
    tmp <- REPRO_20230505_hco %>% filter(is.na(maxINSNO)) 
    
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "FARMID", "INSNO", "maxINSNO"), 
                path="errors/14_maxINSNO.NA.csv", 
                msg=paste("(is.na(maxINSNO)) =====  N=", nrow(tmp))
    )
}
REPRO_20230505_hco <- REPRO_20230505_hco %>%    
    filter(!is.na(maxINSNO))
nrow(REPRO_20230505_hco)  # 647813

message("GL(임신 기간)이 240일 이상 320일 이하인 데이터만 유지 ")
{
    tmp <- REPRO_20230505_hco %>% filter(!(GL >= 240 & GL <= 320)) 
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "FARMID", "INSNO", "GL"), 
                path="errors/15_GL.NE240_320.csv", 
                msg=paste("(is.na(maxINSNO)) =====  N=", nrow(tmp))
    )
}
REPRO_20230505_hco <- REPRO_20230505_hco %>% filter(GL >= 240 & GL <= 320) 

{
    tmp <- REPRO_20230505_hco %>% filter(!(ISCHECK == 1)) 
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "FARMID", "INSNO", "ISCHECK"), 
                path="errors/16_ISCHECK.NE1.csv", 
                msg=paste("(is.na(ISCHECK)) =====  N=", nrow(tmp))
    )
}
REPRO_20230505_hco <- REPRO_20230505_hco %>% filter(ISCHECK == 1) 
nrow(REPRO_20230505_hco)  # 292426


COWID <- REPRO_20230505_hco$COWID
GL_280 <- REPRO_20230505_hco$GL_280
i <- data.frame(COWID, GL_280)

message("# GLcheck : 0 중복아님, 1 중복, 2 중복된 행 바로 이전 행(제거 대상)")
GLcheck <- 0    
i <- cbind(i, GLcheck)
i[duplicated(i),3] <- 1
i[which(i$GLcheck == 1)-1,3] <- 2
i <- data.frame(i[,3])
names(i) <- "GLcheck"

# head(i)
# is.data.frame(i)
message("GLcheck filter (delete if 2) ")
REPRO_20230505_hco <- cbind(REPRO_20230505_hco, i) 

{
    tmp <- REPRO_20230505_hco %>% filter(!(GLcheck != 2)) 
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "INSNO", "GL", "GL_280", "GLcheck"), 
                path="errors/17_GLcheck.EQ2.csv", 
                msg=paste("(GLcheck != 2) =====  N=", nrow(tmp))
    )
}

REPRO_20230505_hco <- REPRO_20230505_hco %>% filter(GLcheck != 2) 
nrow(REPRO_20230505_hco)  # 292041


# write_feather(REPRO_20230505_hco,
#               "REPRO_20230505_hco_before_HYS_delete.feather",
#               compression = "uncompressed")

# REPRO_20230505_hco <- read_feather("REPRO_20230505_hco_before_HYS_delete.feather")
# nrow(REPRO_20230505_hco) # 292041
{
    tmp <- REPRO_20230505_hco %>% filter(!(maxINSNO < 12)) 
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "INSNO", "maxINSNO"), 
                path="errors/18_maxINSNO.GE12.csv", 
                msg=paste("(maxINSNO>=12) =====  N=", nrow(tmp))
    )
}

message("Filter maxINSNO if >11")
REPRO_20230505_hco <- REPRO_20230505_hco %>% filter(maxINSNO < 12) 
nrow(REPRO_20230505_hco) # 292034

message( "미경산우 수태율 계산")
REPRO_20230505_hco <-
    REPRO_20230505_hco %>% 
    mutate(HCR = round(100 / maxINSNO, 2))    

REPRO_20230505_hco_final <- REPRO_20230505_hco
# write_feather(REPRO_20230505_hco_final,"REPRO_20230505_hco_final.feather", compression = "uncompressed")


# HeiferDataSet 2 ##############################################################
# REPRO_20230505_hco_final<- read_feather("REPRO_20230505_hco_final.feather")

message("1st quartile of age")
First_QR = quantile(REPRO_20230505_hco_final$AGE, 0.25, na.rm = TRUE)
print(First_QR)

REPRO_20230505_hco_final <- REPRO_20230505_hco_final %>% 
    ungroup() %>% 
    mutate(AGEgroup = ifelse(AGE < First_QR, 1, 2))    

message("# 나이를 1분위수 기준으로 2개 그룹으로 분류, 
# 나이를 월 단위로 변환하여 정수로 저장")
REPRO_20230505_hco_final <- REPRO_20230505_hco_final %>% 
    mutate(AGEgroupm = round(AGE/30.417))    
nrow(REPRO_20230505_hco_final) # 292034

message("Filter by monthly age group: Accept 9-25")
{
    tmp <- REPRO_20230505_hco_final %>% filter(!(AGEgroupm > 8 & AGEgroupm < 26 )) 
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "AGE", "AGEgroupm"), 
                path="errors/19_AGEgroupm8_26.csv", 
                msg=paste("!(AGEgroupm > 8 & AGEgroupm < 26 ) =====  N=", nrow(tmp))
    )
}

REPRO_20230505_hco_final <- REPRO_20230505_hco_final %>% 
    filter(AGEgroupm > 8 & AGEgroupm < 26 )   
nrow(REPRO_20230505_hco_final) # 292014

message("# 최대 인공수정 횟수가 결측인 경우 삭제 ")
{
    tmp <- REPRO_20230505_hco_final %>% filter(is.na(maxINSNO)) 
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "AGE", "AGEgroupm"), 
                path="errors/20_maxINSNO.NA.csv", 
                msg=paste("is.na(maxINSNO) =====  N=", nrow(tmp))
    )
}

REPRO_20230505_hco_final <- REPRO_20230505_hco_final %>% 
    filter(!is.na(maxINSNO))    
nrow(REPRO_20230505_hco_final)  # 292014

message("# 부 등록번호가 없는 경우 삭제 ")
REPRO_20230505_hco_final <- REPRO_20230505_hco_final %>% 
    filter(!is.na(s_regno))     
nrow(REPRO_20230505_hco_final)  # 292014

# 부 등록번호가 KPN인 경우 삭제
{
    tmp <- REPRO_20230505_hco_final %>% filter(!(s_regno!= "KPN")) 
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "semencode", "s_regno"), 
                path="errors/21_KPN.csv", 
                msg=paste("KPN =====  N=", nrow(tmp))
    )
}

REPRO_20230505_hco_final <- REPRO_20230505_hco_final %>% 
    filter(s_regno!= "KPN")     
nrow(REPRO_20230505_hco_final) # 285744

# 분만일령 계산
REPRO_20230505_hco_final <- REPRO_20230505_hco_final %>%    
    mutate(CALVAGE = as.numeric(BUNDATE_next - BIRTHDAY ))

REGNO <- REPRO_20230505_hco_final$REGNO     # 미경산우 데이터 변수 추출
HYS <- REPRO_20230505_hco_final$HYS
HY <- REPRO_20230505_hco_final$HY
ISmonth <- REPRO_20230505_hco_final$ISmonth
maxINSNO <- REPRO_20230505_hco_final$maxINSNO
HCR <- REPRO_20230505_hco_final$HCR
AGEgroup <- REPRO_20230505_hco_final$AGEgroup
CALVAGE <- REPRO_20230505_hco_final$CALVAGE
SSIRE <- REPRO_20230505_hco_final$s_regno
AGEgroupm <- REPRO_20230505_hco_final$AGEgroupm

# 새로운 데이터 프레임 생성 / 부등록번호 자릿수 12자리 설정
HeiferDataSet <- data.frame(REGNO, HYS, HY, ISmonth, AGEgroup, AGEgroupm, CALVAGE, maxINSNO, SSIRE, HCR )

names(HeiferDataSet)   

HeiferDataSet[which(nchar(HeiferDataSet$SSIRE) < 9),9] <- NA
HeiferDataSet[which(nchar(HeiferDataSet$REGNO) == 9),1] <- paste0("000", HeiferDataSet[which(nchar(HeiferDataSet$REGNO) == 9),1])
HeiferDataSet[which(nchar(HeiferDataSet$REGNO) == 11),1] <- paste0("0", HeiferDataSet[which(nchar(HeiferDataSet$REGNO) == 11),1])
HeiferDataSet[which(nchar(HeiferDataSet$SSIRE) == 9),9] <- paste0("000", HeiferDataSet[which(nchar(HeiferDataSet$SSIRE) == 9),9])
HeiferDataSet[which(nchar(HeiferDataSet$SSIRE) == 11),9] <- paste0("0", HeiferDataSet[which(nchar(HeiferDataSet$SSIRE) == 11),9])
nrow(HeiferDataSet) # 285744

message("Filter missing sire regno arise from conversion error")
{
    tmp <-HeiferDataSet %>% filter(is.na(SSIRE)) 
    save_animal(tmp, cols = c("REGNO", "SSIRE"), 
                path="errors/22_SSIRE.NA.csv", 
                msg=paste("is.na(SSIRE) =====  N=", nrow(tmp))
    )
}
HeiferDataSet <- HeiferDataSet %>% filter(!is.na(SSIRE))
nrow(HeiferDataSet)  # 277041

tmp_heifer  = HeiferDataSet
dim(tmp_heifer)
cg_var = "HY"
cg_count =  1

HeiferDataSet <- HeiferDataSet %>%
    dplyr::add_count(!!sym(cg_var), name = "n") %>%
    filter(n >= cg_count) %>% 
    select(-n)
nrow(HeiferDataSet)


HeiferDataSet$HCR = round(HeiferDataSet$HCR, 2)



# write_feather(HeiferDataSet, 
#               "HeiferDataSet230808.all_columns.feather", 
#               compression = "uncompressed")

write.csv(HeiferDataSet, 
          file = paste0("HeiferDataSet230808_", cg_var, cg_count, ".csv"), 
          quote = FALSE, 
          na = "NA", 
          row.names = FALSE) 
library(stringi)
HeiferDataSet_final = HeiferDataSet %>% 
    select(REGNO, HY, ISmonth, AGEgroupm, HCR) %>% 
    mutate(HYIm= stri_join(HY, ISmonth)) %>% 
    select(REGNO, HY, ISmonth, HYIm, AGEgroupm, HCR)

head(HeiferDataSet_final)
nrow(HeiferDataSet_final)

fwrite(HeiferDataSet_final, 
       sep= " ",
       file = paste0("HeiferDataSet230808_", cg_var, cg_count, ".txt"))


# CowDataSet ###################################################################
#rm(list = ls())
#load(file="REPRO_20230505_cow.RData")    # 경산우 자료 불러오기

REPRO_20230505_cow <- read_feather("REPRO_20230505_cow.feather")
nrow(REPRO_20230505_cow) # 4,825,486

k <- REPRO_20230505_cow %>% 
    group_by(COWID, PARI) %>% 
    summarise(min_ISdate = min(ISDATEISDATE), 
              max_ISdate = max(ISDATEISDATE), 
              n = n(), 
              maxINSNO = max(INSNO))    # 수정일 기초통계

k <- as.data.frame(k)

REPRO_20230505_cow %>% select(COWID, PARI)
REPRO_20230505_cow <- left_join(REPRO_20230505_cow, 
                                k, 
                                by = c("COWID" = "COWID", "PARI" = "PARI"))    # 수정일 기초통계 병합
dim(REPRO_20230505_cow)

# Filter maxINSNO and PARI-wise INSDATE count mismatch
{
    tmp <-REPRO_20230505_cow %>% filter(!(n == maxINSNO)) 
    save_animal(tmp, cols = c("COWID", "REGNO", "FARMID", "maxINSNO"), 
                path="errors/23_maxINSNO.EQN.csv", 
                msg=paste("NOT(n == maxINSNO) =====  N=", nrow(tmp))
    )
}
REPRO_20230505_cow <- REPRO_20230505_cow %>% filter(n == maxINSNO)
dim(REPRO_20230505_cow) # 4825469      


k2 <- REPRO_20230505_cow %>% group_by(FARMID) %>% summarise(n = n()) # %>% ungroup()

# 인공수정 횟수가 1회인 경우만 추출 
k3 <- REPRO_20230505_cow[which(REPRO_20230505_cow$maxINSNO == 1),] %>%    
    group_by(FARMID) %>% summarise(n = n())

k4 <- left_join(k2, k3, by = "FARMID") %>%    # 인공수정 횟수가 모두 1회인 농장 삭제 과정? 
    filter(n.x == n.y) %>% 
    arrange(desc(n.x)) %>% 
    mutate(ISerror = 1)

k4 <- k4[,-c(2,3)]

# tmp <- REPRO_20230505_cow; 
# REPRO_20230505_cow <- tmp

REPRO_20230505_cow <- left_join(REPRO_20230505_cow, k4, by = "FARMID")
{
    tmp <-REPRO_20230505_cow %>% filter(!is.na(ISerror))
    save_animal(tmp, cols = c("COWID", "REGNO", "FARMID", "INSNO", "ISerror"), 
                path="errors/24_ISerror.NNA.csv", 
                msg=paste("NOT(is.na(ISerror)) =====  N=", nrow(tmp))
    )
}
REPRO_20230505_cow <- REPRO_20230505_cow %>% filter(is.na(ISerror))
REPRO_20230505_cow <- REPRO_20230505_cow[, -which(names(REPRO_20230505_cow) == "ISerror")]

#rm(k, k2, k3, k4)

message("# 임신기간이 240일 이상, 320일 이하인 ")
{
    tmp <- REPRO_20230505_cow %>% filter(!(GL >= 240 & GL <= 320)) 
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "FARMID", "INSNO", "GL"), 
                path="errors/25_COW_GL.NE240_320.csv", 
                msg=paste("(!(GL >= 240 & GL <= 320)) =====  N=", nrow(tmp))
    )
}
REPRO_20230505_cow <- REPRO_20230505_cow %>% filter(GL >= 240 & GL <= 320) 

{
    tmp <- REPRO_20230505_cow %>% filter(!(ISCHECK == 1)) 
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "FARMID", "INSNO", "ISCHECK"), 
                path="errors/26_COW_ISCHECK.NE1.csv", 
                msg=paste("(NOT(ISCHECK==1) =====  N=", nrow(tmp))
    )
}
REPRO_20230505_cow <- REPRO_20230505_cow %>% filter(ISCHECK == 1)  
    
nrow(REPRO_20230505_cow)
# tmp = REPRO_20230505_cow   # BY AM 
# REPRO_20230505_cow = tmp # BY AM

COWID <- REPRO_20230505_cow$COWID
GL_280 <- REPRO_20230505_cow$GL_280
PARI <- REPRO_20230505_cow$PARI   # BY AM


########## by AM
i <- data.frame(COWID, PARI, GL_280)
GLcheck <- 0
i <- cbind(i, GLcheck)
i$GLcheck[duplicated(i[c("COWID", "PARI")])] <- 1
dups_idx <- which(i$GLcheck == 1)
i$GLcheck[dups_idx - 1] <- 2
i <- data.frame(i[,4])
names(i) <- "GLcheck"

REPRO_20230505_cow <- cbind(REPRO_20230505_cow, i)
message("Filter GLcheck. Delete if 2")
{
    tmp <- REPRO_20230505_cow %>% filter(!(GLcheck != 2)) 
    print(names(tmp))
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "GL", "GL_280", "GLcheck"), 
                path="errors/27_COW_ISCHECK.NE1.csv", 
                msg=paste("(NOT(GLcheck != 2) =====  N=", nrow(tmp))
    )
}
REPRO_20230505_cow <- REPRO_20230505_cow %>% 
    filter(GLcheck != 2)
nrow(REPRO_20230505_cow)

tmpdf <- REPRO_20230505_cow

######## BY AM
message("Delete if maxINSNO > 11")
{
    tmp <- REPRO_20230505_cow %>% filter(!(maxINSNO < 12)) 
    print(names(tmp))
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "maxINSNO"), 
                path="errors/28_COW_maxINSNO.GT11.csv", 
                msg=paste("(NOT(maxINSNO < 12) =====  N=", nrow(tmp))
    )
}
REPRO_20230505_cow <- REPRO_20230505_cow %>% filter(maxINSNO < 12) 
nrow(REPRO_20230505_cow)

message("Calculate CCR from maxINSNO")
REPRO_20230505_cow <- REPRO_20230505_cow %>% mutate(CCR = round(100/maxINSNO, 2))
nrow(REPRO_20230505_cow)

REPRO_20230505_cow_1 <- REPRO_20230505_cow
REPRO_20230505_cow_1 <- ungroup(REPRO_20230505_cow_1)

message("CF : 첫 수정에서 분만일까지의 간격 형질 계산  ")
REPRO_20230505_cow_1 <- REPRO_20230505_cow_1 %>% 
    mutate(CF = as.numeric(min_ISdate - BUNDATE))    
nrow(REPRO_20230505_cow)

# REPRO_20230505_cow_1 %>% select(CF, CCR)

message("FL : 첫 수정에서 마지막 수정까지의 간격")
REPRO_20230505_cow_1 <- REPRO_20230505_cow_1 %>% 
    mutate(FL = as.numeric(max_ISdate - min_ISdate))    
nrow(REPRO_20230505_cow)

message("DO: 공태일수 계산")
REPRO_20230505_cow_1 <- REPRO_20230505_cow_1 %>% 
    mutate(DO = as.numeric(ISDATEISDATE - BUNDATE))   
nrow(REPRO_20230505_cow)

REPRO_20230505_cow_2 <- REPRO_20230505_cow_1
nrow(REPRO_20230505_cow_2)

message("# CF 기준설정 20-230 ")
{
    tmp <- REPRO_20230505_cow_2 %>% filter(!(CF>=20 & CF<=230)) 
    print(names(tmp))
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "CF"), 
                path="errors/29_COW_CF.NOT20_230.csv", 
                msg=paste("(NOT(CF>=20 & CF<=230) =====  N=", nrow(tmp))
    )
}
REPRO_20230505_cow_2 <- REPRO_20230505_cow_2 %>% filter(CF>=20 & CF<=230)   
nrow(REPRO_20230505_cow_2)  #    1047003

message("# FL 기준설정 <=365")
{
    tmp <- REPRO_20230505_cow_2 %>% filter(!(FL<=365)) 
    print(names(tmp))
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI", "FL"), 
                path="errors/30_COW_FL.GT365.csv", 
                msg=paste("(NOT(FL<=365) =====  N=", nrow(tmp))
    )
}
REPRO_20230505_cow_2 <- REPRO_20230505_cow_2 %>% filter(FL<=365)    
nrow(REPRO_20230505_cow_2)  #    1027172

message(" # 3산차 데이터만 활용")
{
    tmp <- REPRO_20230505_cow_2 %>% filter(!(PARI < 4)) 
    print(names(tmp))
    save_animal(tmp, cols = c("COWID", "REGNO", "PARI"), 
                path="errors/31_COW_PARI.LT4.csv", 
                msg=paste("(NOT(PARI<4) =====  N=", nrow(tmp))
    )
}
#REPRO_20230505_cow_2 <- REPRO_20230505_cow_2 %>% filter(PARI < 4)   
#nrow(REPRO_20230505_cow_2)  #    1027172

REPRO_20230505_cow_3 <- REPRO_20230505_cow_2

message("# 분만일령 계산")
REPRO_20230505_cow_3 <- REPRO_20230505_cow_3 %>% 
    mutate(CALVAGE = as.numeric(BUNDATE_next - BIRTHDAY ))   

names(REPRO_20230505_cow_3)
COWID <- REPRO_20230505_cow_3$COWID
REGNO <- REPRO_20230505_cow_3$REGNO  # by AM
PARI <- REPRO_20230505_cow_3$PARI
AGE <- REPRO_20230505_cow_3$AGE
HYS <- REPRO_20230505_cow_3$HYS
HY <- REPRO_20230505_cow_3$HY
ISmonth <- REPRO_20230505_cow_3$ISmonth
SSIRE <- REPRO_20230505_cow_3$s_regno
CALVAGE <- REPRO_20230505_cow_3$CALVAGE
GL <- REPRO_20230505_cow_3$GL
INSNO <- REPRO_20230505_cow_3$INSNO
CF <- REPRO_20230505_cow_3$CF
CCR <- REPRO_20230505_cow_3$CCR
FL <- REPRO_20230505_cow_3$FL+1
DO <- REPRO_20230505_cow_3$DO
# HYS1 <- NA
# HYS2 <- NA
# HYS3 <- NA
# HY1 <- NA
# HY2 <- NA
# HY3 <- NA
# ISmonth1 <- NA
# ISmonth2 <- NA
# ISmonth3 <- NA
# SSIRE1 <- NA
# SSIRE2 <- NA
# SSIRE3 <- NA
# CALVAGE1 <- NA
# CALVAGE2 <- NA
# CALVAGE3 <- NA
# CCR1 <- NA
# CCR2 <- NA
# CCR3 <- NA
# INSNO1 <- NA
# INSNO2 <- NA
# INSNO3 <- NA
# CF1 <- NA
# CF2 <- NA
# CF3 <- NA
# FL1 <- NA
# FL2 <- NA
# FL3 <- NA
# DO1 <- NA
# DO2 <- NA
# DO3 <- NA
# AGE1 <- NA
# AGE2 <- NA
# AGE3 <- NA


# 미경산우 데이터 형식 정의

REPRO_20230505_cow_4 <- data.frame(REGNO, PARI, AGE, HYS, HY, ISmonth, SSIRE, CALVAGE, GL, INSNO, CF, CCR, FL, DO)

# 등록번호 자릿수 정의
REPRO_20230505_cow_4[which(nchar(REPRO_20230505_cow_4$SSIRE) < 9),7] <- NA
REPRO_20230505_cow_4[which(nchar(REPRO_20230505_cow_4$REGNO) == 9),1] <- paste0("000", REPRO_20230505_cow_4[which(nchar(REPRO_20230505_cow_4$REGNO) == 9),1])  # by AM
REPRO_20230505_cow_4[which(nchar(REPRO_20230505_cow_4$REGNO) == 11),1] <- paste0("0", REPRO_20230505_cow_4[which(nchar(REPRO_20230505_cow_4$REGNO) == 11),1])  # by AM
REPRO_20230505_cow_4[which(nchar(REPRO_20230505_cow_4$SSIRE) == 9),7] <- paste0("000", REPRO_20230505_cow_4[which(nchar(REPRO_20230505_cow_4$SSIRE) == 9),7])
REPRO_20230505_cow_4[which(nchar(REPRO_20230505_cow_4$SSIRE) == 11),7] <- paste0("0", REPRO_20230505_cow_4[which(nchar(REPRO_20230505_cow_4$SSIRE) == 11),7])
nrow(REPRO_20230505_cow_4)

message("# SSIRE missing filter")
{
    tmp <- REPRO_20230505_cow_4 %>% filter(is.na(SSIRE)) 
    save_animal(tmp, cols = c("REGNO", "PARI", "SSIRE"), 
                path="errors/32_COW_SSIRE.NA.csv", 
                msg=paste("(SSIRE.NA =====  N=", nrow(tmp))
    )
}
REPRO_20230505_cow_4 <- REPRO_20230505_cow_4 %>% 
    filter(!is.na(SSIRE))
nrow(REPRO_20230505_cow_4) # 968880

#message("# REGNO missing filter")
#REPRO_20230505_cow_4 %>% filter(is.na(REGNO))
#REPRO_20230505_cow_4 %>% filter(is.na(SSIRE))


#============== BY AM
cols_to_pivot <- c("INSNO", "CF", "CCR", "FL", "DO", "HYS", "AGE", "HY", "ISmonth", "SSIRE", "CALVAGE", "GL")

REPRO_20230505_cow_4_wide <- REPRO_20230505_cow_4 %>% 
    arrange(REGNO, PARI) %>% 
    select(REGNO, PARI, all_of(cols_to_pivot)) %>%
    pivot_wider(
        id_cols = REGNO,
        names_from = PARI,
        values_from = all_of(cols_to_pivot),
        names_glue = "{.value}{PARI}"
    )


new_names = c("REGNO",
              "INSNO1","INSNO2","INSNO3",
              "HY1","HY2","HY3","HYS1","HYS2","HYS3",
              "ISmonth1","ISmonth2","ISmonth3",
              "SSIRE1","SSIRE2","SSIRE3",
              "CCR1","CCR2","CCR3",
              "CF1","CF2","CF3",
              "DO1","DO2","DO3",
              "FL1","FL2","FL3",
              "AGE1","AGE2","AGE3",
              "CALVAGE1","CALVAGE2","CALVAGE3",
              "GL1","GL2","GL3")


REPRO_20230505_cow_5 <- REPRO_20230505_cow_4_wide %>% 
    select(all_of(new_names))
nrow(REPRO_20230505_cow_5)

tmp = REPRO_20230505_cow_5
#============== BY AM

# REPRO_20230505_cow_5 <- REPRO_20230505_cow_4  ##### by AM
nrow(REPRO_20230505_cow_5)

# Confirm all 3 INSNO is not missing
REPRO_20230505_multiple <- REPRO_20230505_cow_5 %>% 
    filter(!is.na(INSNO1) & !is.na(INSNO2) & !is.na(INSNO3))   
nrow(REPRO_20230505_multiple)

tmp = REPRO_20230505_cow_5
REPRO_20230505_multiple = tmp


######### BY AM
REPRO_20230505_multiple <- REPRO_20230505_multiple %>%     
    filter(!is.na(INSNO1) & !is.na(INSNO2) & !is.na(INSNO3))

######### BY AM
REPRO_20230505_multiple <- REPRO_20230505_multiple %>%    # 사분위수 연령그룹 생성(실제 분석에는 이용하지 않음) 
    mutate(AGEgroup1 = ifelse(AGE1<as.numeric(summary(as.numeric(REPRO_20230505_multiple$AGE1))[2]), 1, 
                              ifelse(AGE1>as.numeric(summary(as.numeric(REPRO_20230505_multiple$AGE1))[5]), 3, 2)),
           AGEgroup2 = ifelse(AGE2<as.numeric(summary(as.numeric(REPRO_20230505_multiple$AGE2))[2]), 1, 
                              ifelse(AGE2>as.numeric(summary(as.numeric(REPRO_20230505_multiple$AGE2))[5]), 3, 2)),
           AGEgroup3 = ifelse(AGE3<as.numeric(summary(as.numeric(REPRO_20230505_multiple$AGE3))[2]), 1, 
                              ifelse(AGE3>as.numeric(summary(as.numeric(REPRO_20230505_multiple$AGE3))[5]), 3, 2)))

names(REPRO_20230505_multiple)
nrow(REPRO_20230505_multiple)

tmpdf = REPRO_20230505_multiple
REPRO_20230505_multiple= tmpdf

################### NOT IN RSCRIPT.R 
message("# 연령그룹을 개월령으로 변경  ")
REPRO_20230505_multiple <- REPRO_20230505_multiple %>%    
    mutate(AGEgroup1m = round(AGE1/30.417),
           AGEgroup2m = round(AGE2/30.417), 
           AGEgroup3m = round(AGE3/30.417))

# Filter by age_gourps boundaries.
{
    tmp <- REPRO_20230505_multiple %>% filter(!(AGEgroup1m > 17 & AGEgroup1m < 43 & AGEgroup2m > 29 & AGEgroup2m < 55 & AGEgroup3m > 41 & AGEgroup3m < 67)) 
    save_animal(tmp, cols = c("REGNO", "AGEgroup1m","AGEgroup2m","AGEgroup3m"), 
                path="errors/33_COW_AGEgroupm.csv", 
                msg=paste("(AGEgroupm = 18_42,30_54,42_66)====  N=", nrow(tmp))
    )
}
REPRO_20230505_multiple <- REPRO_20230505_multiple %>%    
    filter(AGEgroup1m > 17 & AGEgroup1m < 43 & AGEgroup2m > 29 & AGEgroup2m < 55 & AGEgroup3m > 41 & AGEgroup3m < 67)
nrow(REPRO_20230505_multiple)   


names(REPRO_20230505_multiple)    # 모든 변수의 이름을 확인(새로운 변수가 잘 추가 되었는지 확인)
# tmp = REPRO_20230505_multiple

# Parity wise HY frequency count
REPRO_20230505_multiple <- REPRO_20230505_multiple %>% 
    dplyr::add_count(HY1, name="HY_n1") %>% 
    dplyr::add_count(HY2, name="HY_n2") %>% 
    dplyr::add_count(HY3, name="HY_n3")

#minhy = 1; minhys = 4

# write_feather(REPRO_20230505_multiple, "REPRO_20230505_multiple.before_hy.feather")
# REPRO_20230505_multiple <- read_feather("REPRO_20230505_multiple.before_hy.feather")

#REPRO_20230505_multiple <- REPRO_20230505_multiple %>% 
#  filter(HY1count>4 & HY2count>4 & HY3count>4)    # HY 4 초과만 유지 = HY 5개 이상만 남김 ★★★
# REPRO_20230505_multiple <- REPRO_20230505_multiple %>% 
#   filter(HY1count>minhy & HY2count>minhy & HY3count>minhy)    # HY 4 초과만 유지 = HY 5개 이상만 남김 ★★★
# REPRO_20230505_multiple <- REPRO_20230505_multiple %>% 
#   filter(HY_n1>minhy & HY_n2>minhy & HY_n3>minhy)    # HY 4 초과만 유지 = HY 5개 이상만 남김 ★★★
#write_csv(REPRO_20230505_multiple, "REPRO_20230505_multiple_hy4.csv", quote = NULL)



###################### BY AM
tmpdf = REPRO_20230505_multiple
# REPRO_20230505_multiple = tmpdf

# names(REPRO_20230505_multiple)
#nrow(REPRO_20230505_multiple)
#REPRO_20230505_multiple <- tmpdf

# Filter LOOP function
freq_loop1 <- function() {
    REPRO_20230505_multiple <- REPRO_20230505_multiple %>% 
        dplyr::add_count(HY1, name="HY_n1") %>% 
        dplyr::add_count(HY2, name="HY_n2") %>% 
        dplyr::add_count(HY3, name="HY_n3")
    
    REPRO_20230505_multiple <- REPRO_20230505_multiple %>%
        filter(HY_n1 >= minhy & HY_n2 >= minhy & HY_n3 >= minhy)
    
    return (REPRO_20230505_multiple)
}

# Filter HY criteria
minhy = 1
REPRO_20230505_multiple <- tmpdf
nrow(tmpdf)

nrow(REPRO_20230505_multiple)
last_n = nrow(REPRO_20230505_multiple)

for (i in 1:30) {
    REPRO_20230505_multiple = freq_loop1()
    new_n = nrow(REPRO_20230505_multiple)
    if (last_n == new_n){
        break
    }
    last_n = new_n
    cat(i, nrow(REPRO_20230505_multiple), "\n")
}

# View(REPRO_20230505_multiple %>% select(contains("HY")))
# ###################### BY AM
# x = REPRO_20230505_multiple
# REPRO_20230505_multiple = x


REPRO_20230505_multiple[is.na(REPRO_20230505_multiple)] <- 0    # 결측치 '0'으로 변경
REPRO_20230505_multiple[REPRO_20230505_multiple == ""] <- 0     # 빈 문자열도 '0'으로 변경

CowDataSet0807 <- REPRO_20230505_multiple

#rm(list = ls())
#save(CowDataSet0807, file="CowDataSet0807_hy1.RData")
#load(file="CowDataSet0807.RData")

# 3산차 수태율이 미싱이 아닌 데이터 수 확인
nrow(CowDataSet0807 %>% filter(CCR3 != 0))    
names(CowDataSet0807)    # 데이터 변수 목록 확인    

CowDataSet0807 <- CowDataSet0807 %>% mutate(
    CCR1 = round(CCR1, 2),
    CCR2 = round(CCR2, 2),
    CCR3 = round(CCR3, 2),
)
nrow(CowDataSet0807)

CowDataSet0807 <- CowDataSet0807 %>% 
    mutate(
        HYIm1= stri_join(HY1, ISmonth1),
        HYIm2= stri_join(HY2, ISmonth2),
        HYIm3= stri_join(HY3, ISmonth3)
    )

old_list <- c("COWID", "PARI", "AGE", "HYS", "HY", "ISmonth", "SSIRE", "CALVAGE", 
              "GL", "INSNO", "INSNO1", "INSNO2", "INSNO3", "CF", "CF1", "CF2", 
              "CF3", "CCR", "CCR1", "CCR2", "CCR3", "FL", "FL1", "FL2", "FL3", 
              "DO", "DO1", "DO2", "DO3", "HYS1", "HYS2", "HYS3", "HY1", "HY2", 
              "HY3", "ISmonth1", "ISmonth2", "ISmonth3", "SSIRE1", "SSIRE2", 
              "SSIRE3", "CALVAGE1", "CALVAGE2", "CALVAGE3", "AGE1", "AGE2", 
              "AGE3", "GL1", "GL2", "GL3", "AGEgroup1", "AGEgroup2", "AGEgroup3", 
              "AGEgroup1m", "AGEgroup2m", "AGEgroup3m", "HYS1count", "HYS2count", 
              "HYS3count", "HY1count", "HY2count", "HY3count")

cleaned_list <- c(
    "REGNO",
    "HY1", "HY2", "HY3",
    "ISmonth1","ISmonth2","ISmonth3",
    "HYIm1", "HYIm2", "HYIm3",
    "AGEgroup1m","AGEgroup2m", "AGEgroup3m",
    "CF1","CF2","CF3",
    "CCR1", "CCR2", "CCR3",
    "FL1", "FL2", "FL3",
    "DO1", "DO2", "DO3"
)
head(CowDataSet0807)
nrow(CowDataSet0807)
# write.csv(CowDataSet0807, file = paste0("CowDataSet_20230807_hy", minhy, ".csv"), quote = FALSE, na = "NA", row.names = FALSE)
# write_delim(CowDataSet0807[cleaned_list], file = paste0("CowDataSet_20230807_hy", minhy, ".txt"))
# write_delim(CowDataSet0807[cleaned_list], file = paste0("CowDataSet_20230807_hy", minhy, ".txt.tab"), delim = "\t")

write.csv(CowDataSet0807[cleaned_list], file = paste0("CowDataSet_20230807_hy", minhy, ".csv"), 
          quote = FALSE, na = "NA", row.names = FALSE)
write_delim(CowDataSet0807[cleaned_list], file = paste0("CowDataSet_20230807_hy", minhy, ".txt"))

commons_list <- c(
    "REGNO",
    "HY1", "HY2", "HY3",
    "ISmonth1","ISmonth2","ISmonth3",
    "HYIm1", "HYIm2", "HYIm3",
    "AGEgroup1m","AGEgroup2m", "AGEgroup3m"
)
tr_list <- list(
    c("CF1","CF2","CF3"),
    c("CCR1", "CCR2", "CCR3"),
    c("FL1", "FL2", "FL3"),
    c("DO1", "DO2", "DO3")
)

lapply(tr_list, function(tr){
    c(commons_list, tr)
})
result <- Map(c, list(commons_list), tr_list)
result[[1]]

write_blupf90_files <- function(df, commons_list, tr_list){
    result <- Map(c, list(commons_list), tr_list)
    write_delim(df[result[[1]]], file = paste0("CowDataSet_CF123_hy", minhy, ".txt"))    
    write_delim(df[result[[2]]], file = paste0("CowDataSet_CCR123_hy", minhy, ".txt"))    
    write_delim(df[result[[3]]], file = paste0("CowDataSet_FL123_hy", minhy, ".txt"))    
    write_delim(df[result[[4]]], file = paste0("CowDataSet_DO123_hy", minhy, ".txt"))    
}

write_blupf90_files(CowDataSet0807, commons_list, tr_list)




# 
# 
# 
# #write_delim(CowDataSet0807[cleaned_list], file = paste0("CowDataSet_20230807_hy", minhy, ".txt.tab"), delim = "\t")
# 
# # 
# # sink(type = "message")
# # sink()
# 
# # tmpH <- HeiferDataSet_final 
# # setDT(tmpH)
# # tmpH[, plot(.N), by = HY]
# # freq_DT <- tmpH[, plot(.N), by = HY][order(-N)]
# # freq_DT
# # nrow(HeiferDataSet_final)
# # freq_DT[,N]
# # freq_DT[,plot(N)]
# 
# tmpC <- fread(paste0("CowDataSet_20230807_hy1.txt"))
# setDT(tmpC)
# nrow(tmpC)
# freq_DT1 <- tmpC[, .N, by = HY1][order(-N)]
# plt1 <- ggplot(freq_DT1, aes(y = N, x = seq_along(N))) +
#     geom_line()+
#     labs(x="HY level", y="HY freq")+
#     theme_bw(base_size = 16)
# 
# #print(plt1)
# 
# tmpC2 <- fread(paste0("CowDataSet_20230807_hy5.txt"))
# nrow(tmpC2)
# setDT(tmpC2)
# freq_DT2 <- tmpC2[, .N, by = HY1][order(-N)]
# plt2 <- ggplot(freq_DT2, aes(y = N, x = seq_along(N))) +
#     geom_line()+
#     labs(x="HY level", y="HY freq")+
#     theme_bw(base_size = 16)
# 
# #print(plt2)
# 
# library(patchwork)
# 
# (rng1 <- diff(range(plt1$data$HY1, na.rm = TRUE)))
# (rng2 <- diff(range(plt2$data$HY1, na.rm = TRUE)))
# plt1 / plt2 + 
#     plot_layout(widths = c(40000, 4000))
# 
# ggsave("figures/hy_comparison.png", plot=last_plot())
# 
# # plt1 / plt2 +
# #     plot_layout(heights = c(40000, 4000))
# 
# 
# 
# 
# tmpC <- fread(paste0("CowDataSet_20230807_hy1.txt"))
# setDT(tmpC)
# nrow(tmpC)
# freq_DT1 <- tmpC[, .N, by = HY2][order(-N)]
# plt1 <- ggplot(freq_DT1, aes(y = N, x = seq_along(N))) +
#     geom_line()+
#     labs(x="HY level", y="HY freq")+
#     theme_bw(base_size = 16)
# #print(plt1)
# 
# tmpC2 <- fread(paste0("CowDataSet_20230807_hy5.txt"))
# nrow(tmpC2)
# setDT(tmpC2)
# freq_DT2 <- tmpC2[, .N, by = HY2][order(-N)]
# plt2 <- ggplot(freq_DT2, aes(y = N, x = seq_along(N))) +
#     geom_line()+
#     labs(x="HY level", y="HY freq")+
#     theme_bw(base_size = 16)
# 
# #print(plt2)
# 
# library(patchwork)
# 
# (rng1 <- diff(range(plt1$data$HY2, na.rm = TRUE)))
# (rng2 <- diff(range(plt2$data$HY2, na.rm = TRUE)))
# plt1 / plt2 + 
#     plot_layout(widths = c(40000, 4000))
# 
# ggsave("figures/hy2_comparison.png", plot=last_plot())
# 
# 
# 
# tmpC <- fread(paste0("CowDataSet_20230807_hy1.txt"))
# setDT(tmpC)
# nrow(tmpC)
# freq_DT1 <- tmpC[, .N, by = HY3][order(-N)]
# plt1 <- ggplot(freq_DT1, aes(y = N, x = seq_along(N))) +
#     geom_line()+
#     labs(x="HY level", y="HY freq")+
#     theme_bw(base_size = 16)
# #print(plt1)
# 
# tmpC2 <- fread(paste0("CowDataSet_20230807_hy5.txt"))
# nrow(tmpC2)
# setDT(tmpC2)
# freq_DT2 <- tmpC2[, .N, by = HY3][order(-N)]
# plt2 <- ggplot(freq_DT2, aes(y = N, x = seq_along(N))) + 
#     geom_line()+
#     labs(x="HY level", y="HY freq")+
#     theme_bw(base_size = 16)
# 
# #print(plt2)
# 
# library(patchwork)
# 
# (rng1 <- diff(range(plt1$data$HY3, na.rm = TRUE)))
# (rng2 <- diff(range(plt2$data$HY3, na.rm = TRUE)))
# plt1 / plt2 + 
#     plot_layout(widths = c(40000, 4000))
# 
# ggsave("figures/hy3_comparison.png", plot=last_plot(), dpi=300)
