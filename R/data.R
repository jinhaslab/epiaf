#' Korean Working Conditions Survey (KWCS) 7th Wave (2023)
#'
#' @description
#' The 7th Korean Working Conditions Survey conducted in 2023 by the
#' Korean Occupational Safety and Health Agency (KOSHA). This nationwide
#' survey collects comprehensive information about working conditions,
#' occupational hazards, and health outcomes of Korean workers.
#'
#' @format A data frame with 50,195 rows and 439 variables:
#' \describe{
#'   \item{id}{Respondent ID}
#'   \item{wt1, wt2, wt3}{Survey weights for different analysis levels}
#'   \item{area}{Geographic area code}
#'   \item{gender}{Gender (1=Male, 2=Female)}
#'   \item{year}{Survey year}
#'   \item{age}{Age in years}
#'   \item{estat}{Employment status}
#'   \item{country}{Country of origin}
#'   \item{emp_type}{Employment type}
#'   \item{asb1}{Violence - verbal abuse (1=Yes, 2=No, 8=Don't know, 9=Refused)}
#'   \item{asb2}{Violence - unwanted sexual attention (1=Yes, 2=No, 8=Don't know, 9=Refused)}
#'   \item{asb3}{Violence - threats (1=Yes, 2=No, 8=Don't know, 9=Refused)}
#'   \item{asb4}{Violence - humiliating behaviors (1=Yes, 2=No, 8=Don't know, 9=Refused)}
#'   \item{asb5}{Physical violence (1=Yes, 2=No, 8=Don't know, 9=Refused)}
#'   \item{asb6}{Sexual harassment (1=Yes, 2=No, 8=Don't know, 9=Refused)}
#'   \item{asb7}{Bullying/mobbing (1=Yes, 2=No, 8=Don't know, 9=Refused)}
#'   \item{...}{And 420 more variables related to working conditions,
#'              job characteristics, work organization, physical and
#'              psychosocial risk factors, health and safety, and
#'              health outcomes}
#' }
#'
#' @details
#' ## Important Notes:
#' - **Survey Weights**: Always use weights (wt1, wt2, or wt3) for analysis
#'   to ensure representative results. Use \code{\link{tabf_w}} for weighted
#'   descriptive statistics.
#'
#' - **Missing Values**: Codes 8, 9, 77, 88, 99 typically represent
#'   "Don't know" or "Refused" responses. Use \code{\link{recode_missing}}
#'   to convert these to NA.
#'
#' - **Variable Information**: Use \code{\link{find_var}} to search for
#'   variables and \code{\link{var_info}} to get detailed information
#'   about specific variables.
#'
#' ## Common Variable Groups:
#' - Demographics: gender, age, area, country
#' - Employment: emp_type, estat, selfemp_*
#' - Working time: work_hours, overtime, shift work
#' - Physical risks: noise, vibration, chemical exposure
#' - Psychosocial factors: job demands, control, social support
#' - Adverse social behaviors: asb1-asb7 (violence, harassment, bullying)
#' - Health outcomes: general health, mental health, musculoskeletal disorders
#'
#' @source
#' Korean Occupational Safety and Health Agency (KOSHA)
#' \url{https://www.kosha.or.kr}
#'
#' @examples
#' \dontrun{
#' # Load data
#' data(kwcs_2023_7th)
#'
#' # Search for variables
#' find_var("violence")
#' find_var("우울")  # Korean search
#'
#' # Get variable information
#' var_info("gender")
#' var_info("asb1")
#'
#' # Clean data
#' clean_data <- recode_common(kwcs_2023_7th)
#'
#' # Create weighted Table 1
#' tab1 <- tabf_w(clean_data,
#'                stratas = "gender",
#'                catVars = c("age_group"),
#'                weight = "wt1")
#' }
"kwcs_2023_7th"
