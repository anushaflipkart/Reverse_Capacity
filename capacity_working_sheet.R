######################### Reading the August Capcity sheet ###############################
WIP_Capacity_sheet_Aug <- "https://docs.google.com/spreadsheets/d/18LkBz2UI8zikuSYZAGCTF9BFs4eGTatB-xsh74TOfKA/edit?gid=264814807#gid=264814807"


##################  reading OB Sheet ############################
aug_ob <- read_sheet(WIP_Capacity_sheet_Aug, sheet = "OB")
setDT(aug_ob)

aug_ob <- aug_ob[1:205, ]
colnames(aug_ob) <- as.character(aug_ob[3, ])
aug_ob <- aug_ob[-c(1:3), ]
aug_ob <- aug_ob[,0:36]
aug_ob <- clean_names(aug_ob)


aug_ob <- aug_ob %>%
  filter(`function` %in% c("RIWIT XD Out (To NL)", "RIWIT OUT (to NL-1)"))


aug_ob_clean <- aug_ob %>%
  pivot_longer(
    cols = starts_with("list_"),
    names_to = "Date",
    values_to = "Capacity"
  ) %>%
  mutate(
    Date = str_remove(Date, "list_"),
    Date = as_datetime(as.numeric(Date))
  )


aug_ob_clean <- aug_ob_clean %>%
  mutate(
    Capacity = as.numeric(Capacity),
    Capacity = round(Capacity)
  )

setDT(aug_ob_clean)
setDT(aug_ob_clean)

aug_ob_clean$Tag <- ifelse(aug_ob_clean$`function` == "RIWIT XD Out (To NL)", 
                           "SH to NL",
                           ifelse(aug_ob_clean$`function` == "RIWIT OUT (to NL-1)", 
                                  "DS to NL", 
                                  NA))

aug_ob_clean <- subset(aug_ob_clean, select = -c(sh, key,`function`))

aug_ob_clean <- aug_ob_clean %>%
  drop_na(Date, Capacity)

#####################Reading IB sheet #############################
aug_ib <- read_sheet(WIP_Capacity_sheet_Aug, sheet = "IB")
setDT(aug_ib)



aug_ib <- aug_ib[1:205, ]
colnames(aug_ib) <- as.character(aug_ib[3, ])
aug_ib <- aug_ib[-c(1:3), ]
aug_ib <- aug_ib[,0:36]
aug_ib <- clean_names(aug_ib)


aug_ib <- aug_ib %>%
  filter(`function` %in% c("RIWIT IN (From DS)", "RIWIT XD IN (From DS)"))


aug_ib_clean <- aug_ib %>%
  pivot_longer(
    cols = starts_with("list_"),
    names_to = "Date",
    values_to = "Capacity"
  ) %>%
  mutate(
    Date = str_remove(Date, "list_"),
    Date = as_datetime(as.numeric(Date))
  )

aug_ib_clean <- aug_ib_clean %>%
  mutate(
    Capacity = as.numeric(Capacity),
    Capacity = round(Capacity)
  )

setDT(aug_ib_clean)
setDT(aug_ib_clean)

aug_ds_sh <- aug_ib_clean %>%
  filter(`function` %in% c("RIWIT IN (From DS)", "RIWIT XD IN (From DS)")) %>%
  group_by(sh_code, Date) %>%
  summarise(Capacity = sum(Capacity, na.rm = TRUE), .groups = 'drop') %>%
  mutate(Tag = "DS to SH")

aug_capacity = rbind(aug_ob_clean,aug_ds_sh)

DS_Network_Master<-gcs_get_object("ipc/Nav/IPC_Hyperlocal/DS_Network_Master.csv",bucket = gcs_bucket2)
setDT(DS_Network_Master)

routes_ds_sh <- DS_Network_Master %>%
  select(DS, SH_P0, SH_P1) %>%
  pivot_longer(
    cols = c(SH_P0, SH_P1),
    values_to = "Join_Key"
  ) %>%
  transmute(
    Join_Key,
    Source = DS,
    Destination = Join_Key, 
    Tag = "DS to SH"
  )


routes_ds_nl <- DS_Network_Master %>%
  transmute(
    Join_Key = SH_Reverse, # sh_code will match this
    Source = DS,
    Destination = NL_Reverse,
    Tag = "DS to NL"
  )


routes_sh_nl <- bind_rows(
  DS_Network_Master %>% transmute(Join_Key = SH_P0, Source = SH_P0, Destination = NL_P0),
  DS_Network_Master %>% transmute(Join_Key = SH_P1, Source = SH_P1, Destination = NL_P1)
) %>%
  mutate(Tag = "SH to NL")



routes_master <- bind_rows(
  routes_ds_sh,
  routes_ds_nl,
  routes_sh_nl
) %>%
  filter(!is.na(Join_Key) & Join_Key != "" & !is.na(Destination) & Destination != "") %>%
  distinct()

aug_capacity_final <- aug_capacity %>%
  left_join(routes_master, by = c("sh_code" = "Join_Key", "Tag" = "Tag"))



aug_capacity_final <- aug_capacity_final %>%
  select(
    Date,
    Original_sh_code = sh_code, 
    Tag,
    Source,
    Destination,
    Capacity
  )

aug_capacity_final <- aug_capacity_final %>%
  filter(
    str_detect(Source,"_wh")
  )


aug_capacity_final <- aug_capacity_final %>%
  group_by(Date, Tag,Destination) %>%
  mutate(Proportional_Capacity = Capacity / n()) %>%
  ungroup()

aug_capacity_final<- aug_capacity_final %>%
  mutate(Proportional_Capacity = round(Proportional_Capacity))

gcs_upload(
  aug_capacity_final,
  bucket = gcs_bucket2,
  name = "ipc/Nav/IPC_Hyperlocal/Reverse/Aug_capacity.csv",
  object_function = gcs_save_csv,
  predefinedAcl = "bucketLevel"
)