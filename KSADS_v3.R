library(tidyverse)

df_ksads = read.csv("/Users/luchen/Documents/Xi/SuStaIn/Data/mh_p_ksads_ss.csv", header = TRUE)
#df_ksads = read.table("/Users/luchen/Documents/Xi/SuStaIn/Data/abcd_ksad01.txt", header = TRUE, sep = "\t")
#df_ksads = read.csv("/Users/luchen/Documents/Xi/SuStaIn/Data/mh_p_ksads_ss.csv", header = TRUE)



make_binary_composite = function(cols) {
  dplyr::case_when(
    dplyr::if_any(dplyr::all_of(cols), ~ . == 1) ~ 1,
    dplyr::if_all(dplyr::all_of(cols), ~ is.na(.)) ~ NA_real_,
    TRUE ~ 0
  )
}

depression_items = c("major_depressive","persistent_depressive")
anxiety_items = c("agoraphobia","panic_disorder", "separation_anxiety","specific_phobia","social_anxiety","generalized_anxiety")
bd_c_items = c("bd1_manic_c","bd1_depressed_c","bd1_hypomanic_c","bd2_hypomanic_c", "bd2_depressed_c","unspecified_bd_c")
bd_p_items = c("bd2_hypomanic_p","bd1_manic_p","bd1_depressed_p","unspecified_bd_p")
feeding_eating_items = c("bing_eating","restrict_eating","bulimia","binge_eating")
psychotic_items = c("hallucinations","delusions","associated_psychotic")
disruptive_behavior_items = c("oppositional_defiant_disorder","cd_childhood","cd_adolescent")

df_ksads_agg = df_ksads |>
  mutate(across(starts_with("ksads"), ~if_else(. %in% c(555, 888), NA, .)),
         across(starts_with("ksads"), ~as.numeric(.)),
         src_subject_id = gsub("NDAR_","",src_subject_id))|>
  rename(SubID = src_subject_id)|>
  mutate(# MDD/ persistent/ unspecified Depression Disorder
         major_depressive_c = coalesce(ksads_1_840_p, ksads2_1_790_p),
         major_depressive_p = coalesce(ksads_1_842_p, ksads2_1_792_p),
         persistent_depressive_c = coalesce(ksads_1_843_p, ksads2_1_793_p),
         persistent_depressive_p = coalesce(ksads_1_845_p, ksads2_1_795_p),
         unspecified_depressive_c = ksads_1_846_p, 
         unspecified_depressive_p = ksads_1_847_p,
         # Any depression
         depressive_disorder_c = make_binary_composite(paste0(depression_items,"_c")),
         depressive_disorder_p = make_binary_composite(paste0(depression_items,"_p")),
         # Bipolar Disorder
         bd1_manic_c = coalesce(ksads_2_830_p,	ksads2_2_798_p),
         bd1_manic_p = ksads_2_833_p,
         bd1_depressed_c = coalesce(ksads_2_831_p,	ksads2_2_799_p),
         bd1_depressed_p = ksads_2_834_p,
         bd1_hypomanic_c = ksads_2_832_p,
         unspecified_bd_c = ksads_2_838_p,

         bd2_hypomanic_c = coalesce(ksads_2_835_p,	ksads2_2_801_p),
         bd2_hypomanic_p =ksads_2_837_p,
         bd2_depressed_c = coalesce(ksads_2_836_p,	ksads2_2_931_p),
         unspecified_bd_p	= ksads_2_839_p,
         
         bipolar_disorder_c = make_binary_composite(bd_c_items),
         bipolar_disorder_p = make_binary_composite(bd_p_items),
         ## Psychotic Symptom
         hallucinations_c = ksads_4_826_p,
         hallucinations_p = ksads_4_827_p,
         delusions_c = ksads_4_828_p,
         delusions_p = ksads_4_829_p,
         associated_psychotic_c = ksads_4_849_p,
         associated_psychotic_p = ksads_4_850_p,
         
         psychotic_symptoms_c = make_binary_composite(paste0(psychotic_items,"_c")),
         psychotic_symptoms_p = make_binary_composite(paste0(psychotic_items,"_p")),
         # Anxiety
         ## 
         agoraphobia_c =	ksads_6_859_p,
         agoraphobia_p =	ksads_6_860_p,
         ## Panic
         panic_disorder_c = ksads_5_857_p,
         panic_disorder_p = ksads_5_858_p,
         ## Separation Anxiety
         separation_anxiety_c = coalesce(ksads_7_861_p,	ksads2_7_819_p),
         separation_anxiety_p = coalesce(ksads_7_862_p,	ksads2_7_820_p),
         ## Social Anxiety
         social_anxiety_c = coalesce(ksads_8_863_p,	ksads2_8_821_p),
         social_anxiety_p = coalesce(ksads_8_864_p,	ksads2_8_822_p),
         ## Specific Anxiety
         specific_phobia_c = coalesce(ksads_9_867_p,	ksads2_9_825_p),
         specific_phobia_p = coalesce(ksads_9_868_p,	ksads2_9_826_p),
         ## Generalized Anxiety
         generalized_anxiety_c = coalesce(ksads_10_869_p,	ksads2_10_827_p),
         generalized_anxiety_p = coalesce(ksads_10_870_p,	ksads2_10_828_p),
         anxiety_c = make_binary_composite(paste0(anxiety_items,"_c")),
         anxiety_p = make_binary_composite(paste0(anxiety_items,"_p")),
         # OCD
         ocd_c = coalesce(ksads_11_917_p,	ksads2_11_877_p),
         ocd_p = coalesce(ksads_11_918_p,	ksads2_11_878_p),
         # Feeding/eating Disorder
         bing_eating_c = coalesce(ksads_13_929_p,	ksads2_13_890_p),
         bing_eating_p = coalesce(ksads_13_931_p,	ksads2_13_892_p),
         restrict_eating_c = coalesce(ksads_13_932_p,	ksads2_13_893_p),
         restrict_eating_p = coalesce(ksads_13_934_p,	ksads2_13_895_p),
         bulimia_c = coalesce(ksads_13_935_p,	ksads2_13_896_p),
         bulimia_p = coalesce(ksads_13_936_p,	ksads2_13_897_p),
         binge_eating_c = coalesce(ksads_13_938_p,	ksads2_13_899_p),
         binge_eating_p = coalesce(ksads_13_940_p,	ksads2_13_900_p),
         
         feeding_eating_disorder_c = make_binary_composite(paste0(feeding_eating_items,"_c")),
         feeding_eating_disorder_p= make_binary_composite(paste0(feeding_eating_items,"_p")),
         # ADHD
         adhd_c = coalesce(ksads_14_853_p,	ksads2_14_809_p),
         adhd_p = coalesce(ksads_14_854_p,	ksads2_14_810_p),
         
         #  Disruptive Behavior Disorder
         ## Oppositional defiant disorder
         oppositional_defiant_disorder_c  = coalesce(ksads_15_901_p,	ksads2_15_859_p),
         oppositional_defiant_disorder_p  = coalesce(ksads_15_902_p,	ksads2_15_860_p),
         ## Conduct Disorder
         cd_childhood_c = coalesce(ksads_16_897_p,	ksads2_16_855_p),
         cd_adolescent_c = coalesce(ksads_16_898_p,	ksads2_16_856_p),
         
         cd_childhood_p = coalesce(ksads_16_899_p,	ksads2_16_857_p),
         cd_adolescent_p = coalesce(ksads_16_900_p,	ksads2_16_858_p),
         
         disruptive_behavior_c = make_binary_composite(paste0(disruptive_behavior_items,"_c")),
         disruptive_behavior_p = make_binary_composite(paste0(disruptive_behavior_items,"_p")),
         # Post-traumatic
         post_traumatic_stress_c = coalesce(ksads_21_921_p,	ksads2_21_881_p),
         post_traumatic_stress_p = coalesce(ksads_21_922_p,	ksads2_21_883_p),
         # Sleep Problems
         sleep_problems_c = coalesce(ksads_22_969_p,	ksads2_22_929_p),
         sleep_problems_p = coalesce(ksads_22_970_p,	ksads2_22_930_p),
         # Schizophrenia
         schizophrenia_c = ksads_4_851_p,
         schizophrenia_p = ksads_4_852_p,
         # ASD
         autism_c = ksads_18_903_p)|>
  select(-starts_with("ksads"), -starts_with("ksads2"))|>
  mutate(across(where(is.numeric), ~factor(.)))
  

