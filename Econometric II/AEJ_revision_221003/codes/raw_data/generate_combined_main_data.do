* load 2afc data in pilot experiments 
use "C:\Users\JAE JOON LEE\Documents\170824_food_2afc_n57.dta", clear

drop if subj_idx == 2204
drop if subj_idx == 2708

* encode item ids
encode item_l, generate(item_id_1)
encode item_r, generate(item_id_2)

* duplicate the data set to generate two observations for each trial 
* ex) if a trial is Dorritos vs Coke -> (item = Dorritos) vs Coke in one observation, and Dorritos vs (item=Coke) is in another observation. 
expand 2
gen item_id =.
replace item_id = item_id_1 in 1/10450
replace item_id = item_id_2 in 10451/20900


* generate rt_n: rt_n is the rt when the id of the compared item was n. 
forvalues j = 1/20 {
generate rt`j'=.
replace rt`j'=rt in 1/10450 if item_id_2 == `j'
replace rt`j'=rt in 10451/20900 if item_id_1 == `j'
}

* generate choice_n: choice_n is 1 when the compared item n was chosen.
forvalues j = 1/20 {
generate choice`j'=.
replace choice`j'= 1 in 1/10450 if choice == 2 & item_id_2 == `j'
replace choice`j'= 0 in 1/10450 if choice == 1 & item_id_2 == `j'
replace choice`j'= 1 in 10451/20900 if choice == 1 & item_id_1 == `j'
replace choice`j'= 0 in 10451/20900 if choice == 2 & item_id_1 == `j'
}

* generate interaction terms 
forvalues j = 1/20 {
generate choiceXrt`j'= choice`j'*rt`j'
}
drop item_l item_r choice rt response wtp_l wtp_r wtp_l_1 wtp_r_1 wtp_l_2 wtp_r_2 trial
drop bar_cliff_peanut_crunch chex_mix coke godiva_dark_chocolate green hersheys justins_peanut_butter kind_nutsspices luna_choco_cupcake naked_green_machine naked_mango naturally_bare_banana nature_valley__crunchy organic_peeled_paradise pretzel_crisps_original pringles_original red_bull simply_balanced_blueberries starbucks_frappuccino vita_coco

sort subj_idx item_id
collapse (sum) rt* choice*, by(subj_idx item_id)

forvalues j = 1/20 {
replace choice`j'= -1 if item_id == `j'
replace rt`j'= -1 if item_id == `j'
replace choiceXrt`j'= -1 if item_id == `j'
}

save "C:\Users\JAE JOON LEE\Documents\170824_food_2afc_n57_modi.dta"
clear

*add WTP in dataset
use "C:\Users\JAE JOON LEE\Documents\170824_food_wtp_n57.dta", clear
drop if sub == 2204
drop if sub == 2708
encode item, generate(item_id)
label list item_id
ren sub subj_idx
sort subj_idx item_id
drop trial item rt bonus1 bonus2
save "C:\Users\JAE JOON LEE\Documents\170824_food_wtp_n57_modi.dta"
clear

use "C:\Users\JAE JOON LEE\Documents\170824_food_2afc_n57_modi.dta", clear
merge 1:1 subj_idx item_id using 170824_food_wtp_n57_modi
drop _merge
save "C:\Users\JAE JOON LEE\Documents\170824_food_2afc_modi_2.dta"
clear


* load buy dataset and simplify it to combine with 2afc data. 
use "C:\Users\JAE JOON LEE\Documents\170824_food_buying_n57.dta", clear
drop if subj_idx == 2204
drop if subj_idx == 2708

encode item, generate(item_id)
gen response_buy = response
drop wtp wtp_1 wtp_2 price_1 price_2 rt choice trial response item
save "C:\Users\JAE JOON LEE\Documents\170824_food_buy_modi.dta"
clear

use "C:\Users\JAE JOON LEE\Documents\170824_food_2afc_modi_2.dta", clear

* form all pairwise combinations by subject id & item id 
joinby subj_idx item_id using 170824_food_buy_modi
sort subj_idx item_id

save "C:\Users\JAE JOON LEE\Documents\combined.dta"



forvalues i = 1/20 {
replace rt`i' = . if  rt`i'  < 0
}


forvalues i = 1/20 {
bysort subj_idx : egen inv_rt_mean`i' = mean(rt`i')
}
egen inv_rt_mean =rmean(inv_rt_mean1-inv_rt_mean20)



forvalues i = 1/20 {
gen rt_diff_`i' = (rt`i' - inv_rt_mean)^2
}


forvalues i = 1/20 {
bysort subj_idx : egen sum_rt_diff`i' = total(rt_diff_`i')
}

gen sum_all = sum_rt_diff1 + sum_rt_diff2 + sum_rt_diff3 + sum_rt_diff4 + sum_rt_diff5 + sum_rt_diff6 + sum_rt_diff7 + sum_rt_diff8 + sum_rt_diff9 + sum_rt_diff10 + sum_rt_diff11 + sum_rt_diff12 + sum_rt_diff13 + sum_rt_diff14 + sum_rt_diff15 + sum_rt_diff16 + sum_rt_diff17 + sum_rt_diff18 + sum_rt_diff19 + sum_rt_diff20

gen inv_rt_sd = sqrt(sum_all/1519)

drop inv_rt_mean1 - inv_rt_mean20
drop rt_diff_1 - sum_all

gen inv_rt_mean_2 = inv_rt_mean^2
gen inv_rt_mean_3 = inv_rt_mean^3
gen inv_rt_sd_2 = inv_rt_sd^2
gen inv_rt_sd_3 = inv_rt_sd^3

gen price2 = price^2
gen price3 = price^3
gen price4 = price^4


bysort subj_idx : egen yes_percent = mean(response_buy)

forvalues i = 1/20 {
gen priceXrt`i' = price * rt`i'
}

forvalues i = 1/20 {
gen rt`i'_2 = rt`i'^2
}

forvalues i = 1/20 {
gen rt`i'_3 = rt`i'^3
}

forvalues i = 1/20 {
gen choiceXrt`i'_2 = choiceXrt`i'^2
}

forvalues i = 1/20 {
replace choiceXrt`i'_2 = -1 if choiceXrt`i'_2 == 1
}


forvalues i = 1/20 {
gen choiceXrt`i'_3 = choiceXrt`i'^3
}

forvalues i = 1/20 {
gen item`i' = 0
replace item`i' = 1 if item_id == `i'
}


forvalues i = 1/20 {
gen choice_replace`i' = choice`i'
replace choice_replace`i' = 0 if choice_replace`i'  == -1
}

forvalues i = 1/20 {
bysort subj_idx : egen w_`i'= mean(wtp) if item_id == `i'
}

forvalues i = 1/20 {
bysort subj_idx : egen wtp_`i'= mean(w_`i')
}

drop w_1 - w_20

replace subj_idx = 1 if subj_idx == 2101
replace subj_idx = 2 if subj_idx == 2102
replace subj_idx = 3 if subj_idx == 2103
replace subj_idx = 4 if subj_idx == 2104
replace subj_idx = 5 if subj_idx == 2106
replace subj_idx = 6 if subj_idx == 2107
replace subj_idx = 7 if subj_idx == 2201
replace subj_idx = 8 if subj_idx == 2202
replace subj_idx = 9 if subj_idx == 2203
replace subj_idx = 10 if subj_idx == 2205
replace subj_idx = 11 if subj_idx == 2206
replace subj_idx = 12 if subj_idx == 2207
replace subj_idx = 13 if subj_idx == 2301
replace subj_idx = 14 if subj_idx == 2302
replace subj_idx = 15 if subj_idx == 2303
replace subj_idx = 16 if subj_idx == 2304
replace subj_idx = 17 if subj_idx == 2305
replace subj_idx = 18 if subj_idx == 2306
replace subj_idx = 19 if subj_idx == 2401
replace subj_idx = 20 if subj_idx == 2402
replace subj_idx = 21 if subj_idx == 2403
replace subj_idx = 22 if subj_idx == 2404
replace subj_idx = 23 if subj_idx == 2501
replace subj_idx = 24 if subj_idx == 2502
replace subj_idx = 25 if subj_idx == 2503
replace subj_idx = 26 if subj_idx == 2504
replace subj_idx = 27 if subj_idx == 2505
replace subj_idx = 28 if subj_idx == 2506
replace subj_idx = 29 if subj_idx == 2507
replace subj_idx = 30 if subj_idx == 2601
replace subj_idx = 31 if subj_idx == 2602
replace subj_idx = 32 if subj_idx == 2603
replace subj_idx = 33 if subj_idx == 2604
replace subj_idx = 34 if subj_idx == 2605
replace subj_idx = 35 if subj_idx == 2606
replace subj_idx = 36 if subj_idx == 2607
replace subj_idx = 37 if subj_idx == 2608
replace subj_idx = 38 if subj_idx == 2609
replace subj_idx = 39 if subj_idx == 2701
replace subj_idx = 40 if subj_idx == 2702
replace subj_idx = 41 if subj_idx == 2703
replace subj_idx = 42 if subj_idx == 2704
replace subj_idx = 43 if subj_idx == 2705
replace subj_idx = 44 if subj_idx == 2706
replace subj_idx = 45 if subj_idx == 2707
replace subj_idx = 46 if subj_idx == 2709
replace subj_idx = 47 if subj_idx == 2801
replace subj_idx = 48 if subj_idx == 2802
replace subj_idx = 49 if subj_idx == 2803
replace subj_idx = 50 if subj_idx == 2901
replace subj_idx = 51 if subj_idx == 2902
replace subj_idx = 52 if subj_idx == 2903
replace subj_idx = 53 if subj_idx == 2904
replace subj_idx = 54 if subj_idx == 2905
replace subj_idx = 55 if subj_idx == 2906

forvalues i = 1/55 {
gen subj_idx`i' = 0
replace subj_idx`i' = 1 if subj_idx == `i'
}


gen real_p = 0

replace real_p =  1.5 if item_id ==  1
replace real_p =  0.5 if item_id ==  2
replace real_p =  0.5 if item_id ==  3
replace real_p =  4.25 if item_id ==  4
replace real_p =  2.75 if item_id ==  5
replace real_p =  1.75 if item_id ==  6
replace real_p =  2.25 if item_id ==  7
replace real_p =  1.5 if item_id ==  8
replace real_p =  1.25 if item_id ==  9
replace real_p =  3.25 if item_id ==  10
replace real_p =  3.25 if item_id ==  11
replace real_p =  3.25 if item_id ==  12
replace real_p =  0.5 if item_id ==  13
replace real_p =  4.25 if item_id ==  14
replace real_p =  0.5 if item_id ==  15
replace real_p =  0.5 if item_id ==  16
replace real_p =  2 if item_id ==  17
replace real_p =  5.25 if item_id ==  18
replace real_p =  2 if item_id ==  19
replace real_p =  2.25 if item_id ==  20


forvalues i = 1/20 {
bysort subj_idx : egen rt_max`i' = max(rt`i')
}

egen max_rt = rowmax(rt_max1-rt_max20)

forvalues i = 1/20 {
gen choice_temp_`i' = 2*choice`i' - 1
replace choice_temp_`i' = . if  choice_temp_`i' == -3 
}

forvalues i = 1/20 {
gen rt_subtr_`i' = ( max_rt - rt`i' )/ max_rt
}



forvalues i = 1/20 {
gen rt_multi_`i' = choice_temp_`i' * rt_subtr_`i'
}

forvalues i = 1/20 {
replace rt_multi_`i' = 0 if missing(rt_multi_`i')
}

gen rt_new = rt_multi_1 + rt_multi_2 + rt_multi_3 + rt_multi_4 + rt_multi_5 + rt_multi_6 + rt_multi_7 + rt_multi_8 + rt_multi_9 + rt_multi_10 + rt_multi_11 + rt_multi_12 + rt_multi_13 + rt_multi_14 + rt_multi_15 + rt_multi_16 + rt_multi_17 + rt_multi_18 + rt_multi_19 + rt_multi_20

drop rt_max1 - rt_max20
drop max_rt - rt_multi_20


forvalues i = 1/20 {
replace rt`i' = -1 if missing(rt`i')
}

forvalues i = 1/20 {
replace priceXrt`i' = -1 if missing(priceXrt`i')
}

forvalues i = 1/20 {
replace rt`i'_2 = -1 if missing(rt`i'_2)
replace rt`i'_3 = -1 if missing(rt`i'_3)
}


export delimited using "combined_main_data", replace
