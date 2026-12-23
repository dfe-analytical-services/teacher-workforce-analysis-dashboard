# # ---------------------------------------------------------------------------------------------------------------
#
# USER INTERFACE COMPONENTS FOR: *Wider teacher supply metrics* tab
# Contains the Introduction sub-tab and five sub-tabs, one for each category of measures:
# Teacher training and recruitment, Teacher retention and turnover, Teacher supply and sufficiency,
# Teacher qualifications and expertise, and Subject-level teacher supply.
# (Teacher training and recruitment uses data from the Initial Teacher Training Census and Initial Teacher
# Training Performance Profiles. Subject-level teacher supply uses data from the Teacher Workforce Model.
# The others use data from the School Workforce Census)
#
# # ---------------------------------------------------------------------------------------------------------------

wider_metrics_tab_panel <- function() {
  bslib::nav_panel(
    "Wider teacher supply metrics",
    gov_main_layout(
      width = "standard",
      gov_row(
        # Header --------------------------------------------------------------
        column(
          width = 12,
          div(
            id = "wider_metrics_main_col",
            heading_text("Wider teacher supply metrics", level = 1, size = "l")
          )
        ),

        # Tabs ---------------------------------------------------------------
        column(
          width = 12,
          bslib::navset_tab(
            id = "wider_metrics_tabsetpanels",

            #####################################################################

            #   Introduction tab

            #####################################################################

            bslib::nav_panel(
              "Introduction",
              gov_main_layout(
                heading_text("Introduction", level = 2, size = "m"),
                heading_text("About this section", level = 3, size = "s"),
                gov_text(
                  "The ",
                  em("'Wider teacher supply metrics'"),
                  " section of the dashboard can be explored across five areas:"
                ),
                tags$ul(
                  tags$li(
                    gov_text(
                      actionLink("link_to_training_metrics", "Teacher training and recruitment"),
                      " shows the number of postgraduate initial teacher training (PGITT) trainees, the ",
                      "percentage of PGITT trainees that achieved QTS and were teaching in a state-funded school ",
                      "(employment rate), and the percentage of PGITT trainee need met, using data from the ",
                      "Initial Teacher Training Census and the Initial Teacher Training Performance Profiles."
                    )
                  ),
                  tags$li(
                    gov_text(
                      actionLink("link_to_retention_metrics", "Teacher retention and turnover"),
                      " shows historic qualified teacher entrant and leaver rates, and the percentage of ",
                      "teachers still in service after qualifying, using data from the School Workforce Census (SWC)."
                    )
                  ),
                  tags$li(
                    gov_text(
                      actionLink("link_to_supply_metrics", "Teacher supply and sufficiency"),
                      " shows pupil to teacher ratios, teacher vacancy rates and the number of occasional ",
                      "teachers, using data from the School Workforce Census (SWC)."
                    )
                  ),
                  tags$li(
                    gov_text(
                      actionLink("link_to_qualifications_metrics", "Teacher qualifications and expertise"),
                      " shows the percentage of teachers with qualified teacher status (QTS) and the subject ",
                      "specialism rate for secondary subjects, using data from the School Workforce Census (SWC)."
                    )
                  ),
                  tags$li(
                    gov_text(
                      actionLink("link_to_subject_metrics", "Subject-level teacher supply"),
                      " shows full-time equivalent (FTE) teachers per 1,000 pupils and teaching hours for ",
                      "secondary subjects, using data from the Teacher Workforce Model (TWM)."
                    )
                  )
                ),
                gov_text(
                  "The teacher retention and turnover, teacher supply and sufficiency, teacher qualifications ",
                  "and expertise metrics use data from the School Workforce Census (SWC). The subject-level ",
                  "teacher supply metrics use data from the Teacher Workforce Model (TWM) used in the ",
                  "Teacher demand and PGITT need section of this dashboard. The teacher ",
                  "training and recruitment metrics use data from the Initial Teacher Training Census and ",
                  "Initial Teacher Training Performance Profiles. Figures cover England."
                )
              )
            ),

            #####################################################################

            #   Teacher training and recruitment tab
            #   (data from the Initial Teacher Training Census and Initial Teacher Training Performance Profiles)

            #####################################################################

            wider_metrics_subtab_panel(
              prefix = "training",
              title = "Teacher training and recruitment",
              data_source = "Initial Teacher Training Census and Initial Teacher Training Performance Profiles",
              data_source_link = tagList(
                source_link("Initial Teacher Training Census", itt_census_url),
                " and ",
                source_link("Initial Teacher Training Performance Profiles", itt_performance_profiles_url)
              ),
              data_updated = itt_data_updated,
              intro = tagList(
                gov_text(
                  "This section shows historic trends in the number of postgraduate initial teacher ",
                  "training (PGITT) trainees, the percentage of PGITT trainees that achieved qualified ",
                  "teacher status (QTS) and were teaching in a state-funded school (the employment rate), ",
                  "and the percentage of PGITT trainee need met."
                ),
                gov_text(
                  "The number of PGITT trainees and the percentage of PGITT trainee need met come from ",
                  "the Initial Teacher Training Census. The percentage of PGITT trainees that ",
                  "achieved QTS and were teaching in a state-funded school comes from the Initial Teacher Training Performance ",
                  "Profiles. None of the data in this section comes from the School Workforce Census or ",
                  "the Teacher Workforce Model used in the other sections of this dashboard."
                )
              ),
              measure_choices = choices_itt_measure,
              about = tagList(
                gov_text(
                  "Select a measure to view its data. Each line shows a school phase, and hovering over ",
                  "the chart shows the value of every line for that academic year. The source of the ",
                  "selected measure is stated below the chart."
                ),
                gov_text(
                  "On the performance against trainee need chart, a dashed line shows 100%, where ",
                  "the number of trainees recruited equals PGITT trainee need. A dotted vertical line marks ",
                  "the change from the Teacher Supply Model (TSM) to the Teacher Workforce Model (TWM) as the ",
                  "basis for PGITT trainee need, so performance either side of the line is not directly comparable."
                ),
                gov_text(
                  "Percentages and numbers of trainees are shown as labelled on each chart. The y axis ",
                  "starts at zero. Different shaped markers are used for each line as well as different ",
                  "colours."
                )
              ),
              definitions = tagList(
                gov_text(strong("Number of PGITT trainees")),
                gov_text(
                  "The number of trainees recruited to postgraduate initial teacher training in each ",
                  "academic year, from the Initial Teacher Training Census."
                ),
                gov_text(strong("16 month PGITT employment rate")),
                gov_text(
                  "The percentage of PGITT trainees who were awarded qualified teacher status (QTS) and ",
                  "were teaching in a state-funded school, from the Initial Teacher Training Performance Profiles. ",
                  "This is the published employment rate. The academic year is the year in which trainees trained."
                ),
                gov_text(
                  "In the Initial Teacher Training Performance Profiles, the rate is the percentage of trainees ",
                  "who achieved QTS who are employed in a state-funded school in England. Trainees are those with ",
                  "a course outcome, meaning they achieved QTS or ended their training without QTS, in the academic ",
                  "year. Trainee data comes from the Register of trainee teachers, and employment is identified using ",
                  "the School Workforce Census. The most recent year is provisional and is revised in later publications."
                ),
                gov_text(strong("Performance against trainee need")),
                gov_text(
                  "The number of PGITT trainees recruited as a percentage of PGITT trainee need for that ",
                  "academic year, from the Initial Teacher Training Census. Values above 100% mean more trainees were ",
                  "recruited than were needed."
                ),
                gov_text(
                  "PGITT trainee need was calculated using the Teacher Supply Model (TSM) up to ",
                  academic_year_label(itt_twm_first_year - 1L), " and using the Teacher Workforce Model (TWM), ",
                  "which includes an undersupply adjustment, from ", academic_year_label(itt_twm_first_year),
                  ". The two sets of need are not directly comparable, so a dotted line on the chart marks the change."
                )
              )
            ),

            #####################################################################

            #   Teacher retention and turnover tab (data from the School Workforce Census)

            #####################################################################

            wider_metrics_subtab_panel(
              prefix = "retention",
              title = "Teacher retention and turnover",
              intro = gov_text(
                "This section shows historic trends in qualified teacher entrant and leaver rates, and ",
                "the percentage of teachers still in service after qualifying. All of the data in this ",
                "section comes from the School Workforce Census (SWC), rather than from the teacher ",
                "workforce model used in the other sections of this dashboard. Figures cover ",
                "state-funded schools in England, and include primary, secondary and special schools."
              ),
              measure_choices = choices_retention_measure,
              about = tagList(
                gov_text(
                  "Select a measure to view its data. Each line shows a different breakdown ",
                  "of the measure, and hovering over the chart shows the value of every line ",
                  "for that academic year."
                ),
                gov_text(
                  "For the percentage of teachers still in service after qualifying, the academic year ",
                  "is the year teachers qualified. Longer periods after qualifying are only available for ",
                  "earlier years, because the time has not yet passed for more recent years."
                ),
                gov_text(
                  "Rates are shown as percentages. The y axis starts at zero. ",
                  "Different shaped markers are used for each line as well as different colours."
                )
              ),
              definitions = tagList(
                gov_text(strong("Scope")),
                gov_text(
                  "Entrant and leaver rates and the percentage of teachers still in service include teachers in ",
                  "primary, secondary and special state-funded schools. This differs from the Teacher Workforce ",
                  "Model (TWM) used in the Teacher demand and PGITT need section of this dashboard, which ",
                  "excludes special schools, so figures may not be directly comparable."
                ),
                gov_text(strong("Entrant types")),
                gov_text(
                  "Newly qualified entrants (NQEs) are teachers who gain qualified teacher status and ",
                  "are recorded as entering service in the English state-funded schools sector ",
                  "immediately after training."
                ),
                gov_text(
                  "Deferred newly qualified entrants are newly qualified teachers that defer entry into ",
                  "the workforce by 4 to 16 months."
                ),
                gov_text(
                  "Entrants new to the state-funded sector are teachers who enter service having not ",
                  "been employed as a regular teacher in the sector previously and are not newly ",
                  "qualified entrants. This includes those that have only taught in other sectors, ",
                  "e.g. independent schools, Wales, and Scotland."
                ),
                gov_text(
                  "Returners to the state-funded sector are teachers who enter service in the English ",
                  "state-funded schools sector, and are recorded within the School Workforce Census as ",
                  "having worked in the state-funded sector before."
                ),
                gov_text(strong("Leaver types")),
                gov_text(
                  "Leaver rates are shown for teachers who left service because they retired, died, or ",
                  "left for any other reason (out of service)."
                ),
                gov_text(
                  "The total entrant and leaver rates are the sum of the individual types shown. ",
                  "Totals may differ slightly from the sum of the types due to rounding."
                ),
                gov_text(strong("Teachers still in service after qualifying")),
                gov_text(
                  "The percentage of teachers who qualified in each academic year who were still in ",
                  "service 1, 3, 5 and 10 years after qualifying."
                ),
                gov_text(strong("Academic year naming")),
                gov_text(
                  "Leavers follow the SWC naming convention: a teacher that leaves service between the ",
                  "November 2023 and November 2024 SWC is classified as a 2023/24 leaver. This differs ",
                  "from the naming convention used in the Teacher Workforce Model in the other tabs of ",
                  "this dashboard. Leaver rates are therefore available up to 2023/24, one year earlier ",
                  "than entrant rates."
                )
              )
            ),

            #####################################################################

            #   Teacher supply and sufficiency tab (data from the School Workforce Census)

            #####################################################################

            wider_metrics_subtab_panel(
              prefix = "supply",
              title = "Teacher supply and sufficiency",
              intro = gov_text(
                "This section shows historic trends in pupil to teacher ratios, teacher vacancy rates ",
                "and the number of occasional teachers. All of the data in this section comes from the ",
                "School Workforce Census (SWC), rather than from the Teacher Workforce Model used in ",
                "the other sections of this dashboard. Figures cover state-funded schools in England."
              ),
              measure_choices = choices_supply_measure,
              teacher_type_choices = choices_swc_teacher_type,
              about = tagList(
                gov_text(
                  "Select a measure to view its data. Each line shows a different breakdown ",
                  "of the measure, and hovering over the chart shows the value of every line ",
                  "for that academic year."
                ),
                gov_text(
                  "When the pupil to teacher ratio is selected, choose whether to include only ",
                  "qualified teachers, or both qualified and unqualified teachers."
                ),
                gov_text(
                  "Vacancy rates are shown as percentages, pupil to teacher ratios as the number of ",
                  "pupils per teacher and occasional teachers as a headcount. The y axis starts at zero. ",
                  "Different shaped markers are used for each line as well as different colours."
                )
              ),
              definitions = tagList(
                gov_text(strong("Pupil to teacher ratios")),
                gov_text(
                  "Pupil to teacher ratios show the number of pupils for each teacher, separately for ",
                  "state-funded nursery and primary schools and for state-funded secondary schools."
                ),
                gov_text(
                  "Selecting 'Qualified teachers only' counts qualified teachers only. Selecting ",
                  "'Qualified and unqualified teachers' counts both qualified and unqualified ",
                  "teachers, so the ratio is lower."
                ),
                gov_text(
                  "These pupil to teacher ratios are calculated from School Workforce Census (SWC) data. They may ",
                  "differ from the pupil and teacher numbers in the Teacher demand and PGITT need section of this ",
                  "dashboard, which come from the Teacher Workforce Model (TWM), as the TWM excludes special ",
                  "schools and pupil referral units (PRUs)."
                ),
                gov_text(strong("Vacancy rates")),
                gov_text(
                  "Teacher vacancy rates are shown separately for state-funded nursery and primary ",
                  "schools and for state-funded secondary schools."
                ),
                gov_text(
                  "Footnote: vacancy rates are not published directly. The figures shown are ",
                  "calculated based on published data."
                ),
                gov_text(strong("Occasional teachers")),
                gov_text(
                  "The headcount of occasional teachers, which is the number of individual teachers ",
                  "rather than full-time equivalents (FTE). It is shown separately for state-funded ",
                  "nursery and primary schools and for state-funded secondary schools, and in total."
                )
              )
            ),

            #####################################################################

            #   Teacher qualifications and expertise tab (data from the School Workforce Census)

            #####################################################################

            wider_metrics_subtab_panel(
              prefix = "qualifications",
              title = "Teacher qualifications and expertise",
              intro = gov_text(
                "This section shows historic trends in the percentage of teachers with qualified ",
                "teacher status (QTS) and the specialism rate for secondary subjects. All of the data ",
                "in this section comes from the School Workforce Census (SWC), rather than from the ",
                "Teacher Workforce Model used in the other sections of this dashboard. Figures cover ",
                "state-funded schools in England."
              ),
              measure_choices = choices_qualifications_measure,
              breakdown_choices = choices_qualifications_breakdown,
              breakdown_label = "Select up to six subjects to compare:",
              breakdown_multiple = TRUE,
              breakdown_measures = swc_subject_measure_names[["specialism"]],
              about = tagList(
                gov_text(
                  "Select a measure to view its data. Hovering over the chart shows the value for ",
                  "that academic year."
                ),
                gov_text(
                  "When the specialism rate is selected, choose up to six subjects to compare on the same ",
                  "chart. Select 'All subjects' to view or compare against the rate across all secondary ",
                  "subjects. The y axis for the specialism rate always runs ",
                  "from 0% to 100%, so charts can be compared between subjects."
                ),
                gov_text(
                  "Rates are shown as percentages. The y axis starts at zero, except for the percentage of ",
                  "teachers with qualified teacher status, where it starts at 95%. ",
                  "Different shaped markers are used for each line as well as different colours."
                )
              ),
              definitions = tagList(
                gov_text(strong("Qualified teacher status (QTS)")),
                gov_text(
                  "The percentage of teachers who have qualified teacher status, shown separately for ",
                  "state-funded nursery and primary schools and for state-funded secondary schools."
                ),
                gov_text(strong("Specialism rate")),
                gov_text(
                  "The specialism rate is the proportion of hours taught in a subject which were taught ",
                  "by a teacher with a relevant post A level qualification."
                ),
                gov_text(
                  "A selection of subjects and subject groups is available, such as all sciences and all ",
                  "modern foreign languages. 'All subjects' is the rate across all secondary subjects."
                )
              )
            ),

            #####################################################################

            #   Subject-level teacher supply tab
            #   (data from the Teacher Workforce Model)

            #####################################################################

            wider_metrics_subtab_panel(
              prefix = "subject",
              title = "Subject-level teacher supply",
              intro = gov_text(
                "This section shows historic trends in full-time equivalent (FTE) teachers per 1,000 ",
                "pupils and teaching hours for secondary subjects. All of the data in this section comes ",
                "from the Teacher Workforce Model (TWM) used in the other sections of this dashboard, ",
                "rather than from the School Workforce Census (SWC). ",
                "Figures cover state-funded secondary schools in England."
              ),
              data_source = "Teacher Workforce Model (TWM)",
              data_source_link = source_link("Teacher Workforce Model (TWM)", parent_publication),
              data_updated = swc_data_updated,
              measure_choices = choices_subject_measure,
              breakdown_choices = choices_subject_breakdown,
              breakdown_label = "Select up to six subjects to compare:",
              breakdown_multiple = TRUE,
              about = tagList(
                gov_text(
                  "Select a measure, then up to six subjects, to view them over time. Select 'All subjects' ",
                  "to view or compare against the figure across all secondary subjects. Hovering over the ",
                  "chart shows the value of every line for that academic year."
                ),
                gov_text(
                  "The subjects available differ between measures, so the list of subjects updates when ",
                  "a different measure is selected. The selected subject is kept if it is available."
                ),
                gov_text(
                  "Subject figures on this tab cover all teachers of the subject, not only subject ",
                  "specialists. To see how much of the teaching in a subject is delivered by specialists, ",
                  "use the specialism rate on the Teacher qualifications and expertise tab."
                ),
                gov_text(
                  "Teaching hours are shown as a number of hours and FTE teachers per 1,000 pupils as a number. ",
                  "The y axis starts at zero and its upper limit changes to fit the selected subjects, so it ",
                  "is not comparable between charts. Select subjects together to compare them on one scale."
                )
              ),
              definitions = tagList(
                gov_text(strong("Footnote: who is counted as a subject teacher")),
                gov_text(
                  "Teachers are counted against every subject they teach, regardless of their own ",
                  "qualifications. A teacher of a subject on this tab means anyone who teaches that ",
                  "subject, not only teachers who specialise in it. Subject figures should therefore ",
                  "not be treated as a count of specialist teachers."
                ),
                gov_text(strong("Teachers per 1,000 pupils")),
                gov_text(
                  "The number of full-time equivalent (FTE) teachers, rather than the headcount of ",
                  "teachers, teaching each subject in state-funded secondary schools for every 1,000 ",
                  "pupils. 'All subjects' is the figure across all subjects."
                ),
                gov_text(strong("Teaching hours")),
                gov_text(
                  "The number of hours taught in each subject in state-funded secondary schools, from ",
                  "the Teacher Workforce Model (TWM). 'All subjects' is the number of hours taught ",
                  "across all subjects."
                )
              )
            )
          )
        )
      )
    )
  )
}
