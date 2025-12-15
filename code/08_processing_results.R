
# worst off CES-D

which(cesd_overall$plot@data$ces_d_total_pred == max(cesd_overall$plot@data$ces_d_total_pred))
#> 1
head(cesd_overall$plot@data)

# worst off CES-D male

worst_off_CESD_male <- which(cesd_male$plot@data$ces_d_total_pred == max(cesd_male$plot@data$ces_d_total_pred))
cesd_male$plot@data[worst_off_CESD_male,]
#> 1

# worst off CES-D female
worst_off_CESD_female <- which(cesd_female$plot@data$ces_d_total_pred == max(cesd_female$plot@data$ces_d_total_pred))
cesd_female$plot@data[worst_off_CESD_female, ]

# worst off CES-D progressive
worst_off_CESD_prim_sec <- which(cesd_prim_sec$plot@data$ces_d_total_pred == max(cesd_prim_sec$plot@data$ces_d_total_pred))
cesd_prim_sec$plot@data[worst_off_CESD_prim_sec, ]
# age 27.7, years since first symptom 12.5

# worst off CES-D RR
worst_off_CESD_RR <- which(cesd_rrms$plot@data$ces_d_total_pred == max(cesd_rrms$plot@data$ces_d_total_pred))
cesd_prim_sec$plot@data[worst_off_CESD_RR, ]
# age 21.1, time since first symptom 0.06


# worst off MFIS
worst_off_MFIS_overall <- which(mfis_overall$plot@data$mfis_total_pred == max(mfis_overall$plot@data$mfis_total_pred))
mfis_overall$plot@data[worst_off_MFIS_overall,]
# age: 67.4, time since first symptom 10.7, MFIS: 31.3

# worst off MFIS - male
worst_off_mfis_male <- which(mfis_male$plot@data$mfis_total_pred == max(mfis_male$plot@data$mfis_total_pred))
mfis_male$plot@data[worst_off_mfis_male,]
# age 65.2, time since first symptom 30.3, MFIS: 32.1

# worst off MFIS - female
worst_off_mfis_female <- which(mfis_female$plot@data$mfis_total_pred == max(mfis_female$plot@data$mfis_total_pred))
mfis_female$plot@data[worst_off_mfis_female,]
# age 63, time since first symptom 5.4, MFIS: 31.2


# worst off MFIS - progressive
worst_off_mfis_prim_sec <- which(mfis_prim_sec$plot@data$mfis_total_pred == max(mfis_prim_sec$plot@data$mfis_total_pred))
mfis_prim_sec$plot@data[worst_off_mfis_prim_sec,]
#> age 25.5, time since: 10.7, MFIS: 46.6

# worst off MFIS - RR
worst_off_mfis_rrms <- which(mfis_rrms$plot@data$mfis_total_pred == max(mfis_rrms$plot@data$mfis_total_pred))
mfis_rrms$plot@data[worst_off_mfis_rrms,]
#> age: 58.6, time since: 1.8, MFIS: 28



