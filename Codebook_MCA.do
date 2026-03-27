* Обратите внимание, что перед запуском скрипта нужно специфицировать рабочую директорию для корректного импорта файла. Это можно сделать с помощью команды cd "" 
import delimited "individual_respondents_database_2018_2024.csv", bindquote(strict) encoding(UTF-8) maxquotedrows(100) clear 

keep t2_enc t3_enc t4_enc t7_enc t8_enc t17_enc t11_enc t12_enc id_w idind id_i redidi id_h

save "individual_respondents_database_2018_2024.dta", replace

foreach year of numlist 2018 2020 2022 2024 {
	use "individual_respondents_database_2018_2024.dta", clear
	preserve
	keep if id_w == `year'
	list in 1/5

	mca t2_enc t3_enc t4_enc t7_enc t8_enc t17_enc t11_enc t12_enc, method(indicator) dimensions(4)

	scalar dim_1_eigen = e(Ev)[1,1]
	scalar dim_2_eigen = e(Ev)[1,2]
	scalar dim_3_eigen = e(Ev)[1,3]
	scalar dim_4_eigen = e(Ev)[1,4]
	matrix CGS_`year' = e(cGS)

	scalar eigen_sum = dim_1_eigen+dim_2_eigen+dim_3_eigen+dim_4_eigen
	scalar weight_dim_1 = dim_1_eigen/eigen_sum
	scalar weight_dim_2 = dim_2_eigen/eigen_sum
	scalar weight_dim_3 = dim_3_eigen/eigen_sum
	scalar weight_dim_4 = dim_4_eigen/eigen_sum

	predict dim1 dim2 dim3 dim4, dimensions(1 2 3 4)

	gen mca_index_4 = dim1*weight_dim_1+dim2*weight_dim_2+dim3*weight_dim_3+dim4*weight_dim_4
	rename dim1 mca_index_1
	
	mca t7_enc t8_enc t17_enc t11_enc, method(indicator) dimensions(4)
	
	scalar dim_math_1_eigen = e(Ev)[1,1]
	scalar dim_math_2_eigen = e(Ev)[1,2]
	scalar dim_math_3_eigen = e(Ev)[1,3]
	scalar dim_math_4_eigen = e(Ev)[1,4]
	matrix CGS_math_`year' = e(cGS)

	scalar eigen_math_sum = dim_math_1_eigen+dim_math_2_eigen+dim_math_3_eigen+dim_math_4_eigen
	scalar weight_dim_1_math = dim_math_1_eigen/eigen_math_sum
	scalar weight_dim_2_math = dim_math_2_eigen/eigen_math_sum
	scalar weight_dim_3_math = dim_math_3_eigen/eigen_math_sum
	scalar weight_dim_4_math = dim_math_4_eigen/eigen_math_sum

	predict dim1_math dim2_math dim3_math dim4_math, dimensions(1 2 3 4)

	gen mca_math_index_4 = dim1*weight_dim_1_math+dim2*weight_dim_2_math+dim3*weight_dim_3_math+dim4*weight_dim_1_math
	rename dim1_math mca_math_index_1
	list in 1/5
	
	keep id_w idind id_i redidi id_h mca_index_1 mca_index_4 mca_math_index_1 mca_math_index_4
	if `year' == 2018 {
		export delimited "individual_respondents_database_2018_2024_mca.csv", replace
	}
	else {
		save "mca_`year'.dta", replace
		import delimited "individual_respondents_database_2018_2024_mca.csv", clear
		append using "mca_`year'.dta"
		export delimited "individual_respondents_database_2018_2024_mca.csv", replace
	}
	restore
}

clear
svmat double CGS_2024
export delimited using "mca_2024_coordinates.csv", replace
clear
svmat double CGS_2022
export delimited using "mca_2022_coordinates.csv", replace
clear
svmat double CGS_2020
export delimited using "mca_2020_coordinates.csv", replace
clear
svmat double CGS_2018
export delimited using "mca_2018_coordinates.csv", replace

clear
svmat double CGS_math_2024
export delimited using "mca_math_2024_coordinates.csv", replace
clear
svmat double CGS_math_2022
export delimited using "mca_math_2022_coordinates.csv", replace
clear
svmat double CGS_math_2020
export delimited using "mca_math_2020_coordinates.csv", replace
clear
svmat double CGS_math_2018
export delimited using "mca_math_2018_coordinates.csv", replace
