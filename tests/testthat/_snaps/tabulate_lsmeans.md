# tidy.tern_model works as expected

    structure(list(AVISIT = structure(c(1L, 1L, 2L, 2L, 3L, 3L, 4L, 
    4L), levels = c("VIS1", "VIS2", "VIS3", "VIS4"), class = "factor"), 
        ARMCD = structure(c(1L, 2L, 1L, 2L, 1L, 2L, 1L, 2L), levels = c("PBO", 
        "TRT"), class = "factor"), lsm_est = c(33.3318614835373, 
        37.1060915269439, 38.1714499381937, 41.9037537313572, 43.6739743667833, 
        46.7545190401784, 48.3857597462261, 52.7842168221017), lsm_se = c(0.755397358574927, 
        0.762587547080311, 0.611731946791903, 0.602348736962551, 
        0.461762123224099, 0.508631850290074, 1.18864953111098, 1.18775955682986
        ), lsm_df = c(148.145703490406, 143.176472203775, 147.032983242155, 
        143.484428761383, 129.802652878577, 130.134118216553, 134.081435068851, 
        132.624447273528), lsm_ci_lwr = c(31.8391158733331, 35.5987065269253, 
        36.9625271395619, 40.7131299849694, 42.7604201819684, 45.7482614966202, 
        46.0348310962074, 50.4348133502878), lsm_ci_upr = c(34.8246070937415, 
        38.6134765269625, 39.3803727368255, 43.094377477745, 44.5875285515982, 
        47.7607765837366, 50.7366883962448, 55.1336202939157), lsm_n = c(68L, 
        66L, 69L, 71L, 71L, 58L, 67L, 67L), contr_est = c(NA, 3.77423004340664, 
        NA, 3.73230379316347, NA, 3.08054467339509, NA, 4.39845707587563
        ), contr_se = c(NA, 1.07414697568452, NA, 0.858856403360857, 
        NA, 0.689624517770771, NA, 1.68054526803966), contr_df = c(NA, 
        145.551961966958, NA, 145.277128990245, NA, 130.927988753967, 
        NA, 133.388672141442), contr_ci_lwr = c(NA, 1.65128972597149, 
        NA, 2.0348360895313, NA, 1.7162958799538, NA, 1.07449255230113
        ), contr_ci_upr = c(NA, 5.8971703608418, NA, 5.42977149679563, 
        NA, 4.44479346683637, NA, 7.72242159945014), contr_t_stat = c(NA, 
        3.51369982771813, NA, 4.34566684088085, NA, 4.46698833062523, 
        NA, 2.61727973624085), contr_p_value = c(NA, 0.000589148053066584, 
        NA, 2.59446167719712e-05, NA, 1.69704684400698e-05, NA, 0.00988685406692044
        ), contr_p_value_less = c(NA, 0.999705425973467, NA, 0.999987027691614, 
        NA, 0.99999151476578, NA, 0.99505657296654), contr_p_value_greater = c(NA, 
        0.000294574026533292, NA, 1.29723083859856e-05, NA, 8.48523422003491e-06, 
        NA, 0.00494342703346022), contr_relative_reduc = c(NA, -0.113231901112716, 
        NA, -0.0977773649994098, NA, -0.0705350204111037, NA, -0.0909039580848722
        ), conf_level = c(0.95, 0.95, 0.95, 0.95, 0.95, 0.95, 0.95, 
        0.95), mse = c(40.5536637763101, 40.5536637763101, 26.5714832801708, 
        26.5714832801708, 14.897851680678, 14.897851680678, 95.5568420091048, 
        95.5568420091048), df = c(145.551961966958, 145.551961966958, 
        145.277128990245, 145.277128990245, 130.927988753967, 130.927988753967, 
        133.388672141442, 133.388672141442)), row.names = c(NA, -8L
    ), class = "data.frame")

# tidy.tern_model works as expected with subgroup variable

    structure(list(SEX = structure(c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 
    1L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L), levels = c("Male", "Female"
    ), class = "factor"), AVISIT = structure(c(1L, 1L, 2L, 2L, 3L, 
    3L, 4L, 4L, 1L, 1L, 2L, 2L, 3L, 3L, 4L, 4L), levels = c("VIS1", 
    "VIS2", "VIS3", "VIS4"), class = "factor"), ARMCD = structure(c(1L, 
    2L, 1L, 2L, 1L, 2L, 1L, 2L, 1L, 2L, 1L, 2L, 1L, 2L, 1L, 2L), levels = c("PBO", 
    "TRT"), class = "factor"), lsm_est = c(31.2445208610757, 37.2582235044992, 
    38.2090543924723, 43.4665929716765, 42.8841887503025, 46.8607086438338, 
    47.5112487030803, 52.5706630940038, 35.0456010808298, 37.1033532637852, 
    38.044469181396, 40.788301420809, 44.498694860116, 46.7916641949038, 
    49.1765918752577, 52.9646235685696), lsm_se = c(1.11612277485658, 
    1.08947311316468, 0.840708496652222, 0.898429318327466, 0.65231340817786, 
    0.799453034680713, 1.70712181587744, 1.75895801905764, 1.00372985641823, 
    1.04657401209266, 0.846726263101196, 0.77743192712791, 0.646632715158616, 
    0.648933937110951, 1.67964011298692, 1.63164569285435), lsm_df = c(146.129626235047, 
    141.20857145167, 146.62895433567, 146.674188107372, 127.249903232237, 
    126.691178459972, 131.702978497896, 130.463959264361, 143.901784703861, 
    142.772228078008, 150.37022363599, 143.177624852682, 128.473074076866, 
    126.43441527518, 131.743906271187, 130.500644522631), lsm_ci_lwr = c(29.0386928166368, 
    35.1044373362575, 36.5475833646067, 41.6910542937821, 41.5934026175628, 
    45.2786982703743, 44.1343225637941, 49.0908912700054, 33.0616421996926, 
    35.0345704154342, 36.3714517414201, 39.251574064628, 43.2192665131936, 
    45.5074857899285, 45.8540379651468, 49.736724035576), lsm_ci_upr = c(33.4503489055146, 
    39.412009672741, 39.8705254203379, 45.2421316495708, 44.1749748830423, 
    48.4427190172933, 50.8881748423666, 56.0504349180021, 37.029559961967, 
    39.1721361121362, 39.7174866213719, 42.3250287769901, 45.7781232070384, 
    48.0758425998792, 52.4991457853686, 56.1925231015631), lsm_n = c(30L, 
    32L, 35L, 30L, 35L, 23L, 33L, 31L, 38L, 34L, 34L, 41L, 36L, 35L, 
    34L, 36L), contr_est = c(NA, 6.0137026434235, NA, 5.25753857920414, 
    NA, 3.97651989353123, NA, 5.05941439092342, NA, 2.05775218295545, 
    NA, 2.74383223941304, NA, 2.29296933478783, NA, 3.7880316933119
    ), contr_se = c(NA, 1.56066344461495, NA, 1.23237883899232, NA, 
    1.03638879831209, NA, 2.45102020724777, NA, 1.45105885936633, 
    NA, 1.14913014419634, NA, 0.918030234031516, NA, 2.34178670276813
    ), contr_df = c(NA, 144.333433476469, NA, 147.409615242324, NA, 
    128.125624985355, NA, 130.971564921217, NA, 143.282524142974, 
    NA, 146.842045791796, NA, 127.869502701117, NA, 131.168647122021
    ), contr_ci_lwr = c(NA, 2.92899457777657, NA, 2.82212663394643, 
    NA, 1.92586677578448, NA, 0.210701943167976, NA, -0.810496281259204, 
    NA, 0.47286269821929, NA, 0.476471981177439, NA, -0.844525488464494
    ), contr_ci_upr = c(NA, 9.09841070907042, NA, 7.69295052446186, 
    NA, 6.02717301127798, NA, 9.90812683867886, NA, 4.9260006471701, 
    NA, 5.0148017806068, NA, 4.10946668839821, NA, 8.4205888750883
    ), contr_t_stat = c(NA, 3.85329884170333, NA, 4.2661707689683, 
    NA, 3.83689972335439, NA, 2.06420753935954, NA, 1.41810386923523, 
    NA, 2.38774716099018, NA, 2.49770568526734, NA, 1.61758186124903
    ), contr_p_value = c(NA, 0.000174791118230649, NA, 3.53916091017058e-05, 
    NA, 0.000194662968174375, NA, 0.0409719585444927, NA, 0.158331676793138, 
    NA, 0.0182240057112904, NA, 0.0137695684923103, NA, 0.108155064048227
    ), contr_p_value_less = c(NA, 0.999912604440885, NA, 0.999982304195449, 
    NA, 0.999902668515913, NA, 0.979514020727754, NA, 0.920834161603431, 
    NA, 0.990887997144355, NA, 0.993115215753845, NA, 0.945922467975886
    ), contr_p_value_greater = c(NA, 8.73955591153245e-05, NA, 1.76958045508529e-05, 
    NA, 9.73314840871876e-05, NA, 0.0204859792722464, NA, 0.0791658383965692, 
    NA, 0.00911200285564522, NA, 0.00688478424615517, NA, 0.0540775320241137
    ), contr_relative_reduc = c(NA, -0.192472231216557, NA, -0.137599285373572, 
    NA, -0.0927269469100818, NA, -0.106488769060608, NA, -0.0587164185944311, 
    NA, -0.0721217117350343, NA, -0.0515289120724978, NA, -0.0770291626333256
    ), conf_level = c(0.95, 0.95, 0.95, 0.95, 0.95, 0.95, 0.95, 0.95, 
    0.95, 0.95, 0.95, 0.95, 0.95, 0.95, 0.95, 0.95), mse = c(39.7690337219036, 
    39.7690337219036, 25.4790250655899, 25.4790250655899, 14.7359666948017, 
    14.7359666948017, 96.7804542357721, 96.7804542357721, 39.7690337219036, 
    39.7690337219036, 25.4790250655899, 25.4790250655899, 14.7359666948017, 
    14.7359666948017, 96.7804542357721, 96.7804542357721), df = c(144.333433476469, 
    144.333433476469, 147.409615242324, 147.409615242324, 128.125624985355, 
    128.125624985355, 130.971564921217, 130.971564921217, 144.333433476469, 
    144.333433476469, 147.409615242324, 147.409615242324, 128.125624985355, 
    128.125624985355, 130.971564921217, 130.971564921217)), row.names = c(NA, 
    -16L), class = "data.frame")

# s_lsmeans works as expected with MMRM fit when not in reference column

    structure(0.00988685406692248, label = "2-sided p-value")

---

    structure(0.995056572966539, label = "1-sided p-value (less)")

---

    structure(0.00494342703346124, label = "1-sided p-value (greater)")

# a_lsmeans can show two- and one-sided p-values correctly

    Code
      result_two_sided
    Output
                                                            PBO                       TRT          
                                                          (N=105)                   (N=95)         
      —————————————————————————————————————————————————————————————————————————————————————————————
      VIS1                                                                                         
        n                                                   68                        66           
        Adjusted Mean (SE)                            33.332 (0.755)            37.106 (0.763)     
          Adjusted Mean 95% CI                       (31.839, 34.825)          (35.599, 38.613)    
          Adjusted Mean (95% CI)                  33.332 (31.839, 34.825)   37.106 (35.599, 38.613)
        Difference in Adjusted Means (SE)                                        3.774 (1.074)     
          Difference in Adjusted Means 95% CI                                   (1.651, 5.897)     
          Difference in Adjusted Means (95% CI)                              3.774 (1.651, 5.897)  
          Relative Reduction (%)                                                    -11.3%         
          p-value                                                                   <0.001         
      VIS2                                                                                         
        n                                                   69                        71           
        Adjusted Mean (SE)                            38.171 (0.612)            41.904 (0.602)     
          Adjusted Mean 95% CI                       (36.963, 39.380)          (40.713, 43.094)    
          Adjusted Mean (95% CI)                  38.171 (36.963, 39.380)   41.904 (40.713, 43.094)
        Difference in Adjusted Means (SE)                                        3.732 (0.859)     
          Difference in Adjusted Means 95% CI                                   (2.035, 5.430)     
          Difference in Adjusted Means (95% CI)                              3.732 (2.035, 5.430)  
          Relative Reduction (%)                                                     -9.8%         
          p-value                                                                   <0.001         
      VIS3                                                                                         
        n                                                   71                        58           
        Adjusted Mean (SE)                            43.674 (0.462)            46.755 (0.509)     
          Adjusted Mean 95% CI                       (42.760, 44.588)          (45.748, 47.761)    
          Adjusted Mean (95% CI)                  43.674 (42.760, 44.588)   46.755 (45.748, 47.761)
        Difference in Adjusted Means (SE)                                        3.081 (0.690)     
          Difference in Adjusted Means 95% CI                                   (1.716, 4.445)     
          Difference in Adjusted Means (95% CI)                              3.081 (1.716, 4.445)  
          Relative Reduction (%)                                                     -7.1%         
          p-value                                                                   <0.001         
      VIS4                                                                                         
        n                                                   67                        67           
        Adjusted Mean (SE)                            48.386 (1.189)            52.784 (1.188)     
          Adjusted Mean 95% CI                       (46.035, 50.737)          (50.435, 55.134)    
          Adjusted Mean (95% CI)                  48.386 (46.035, 50.737)   52.784 (50.435, 55.134)
        Difference in Adjusted Means (SE)                                        4.398 (1.681)     
          Difference in Adjusted Means 95% CI                                   (1.074, 7.722)     
          Difference in Adjusted Means (95% CI)                              4.398 (1.074, 7.722)  
          Relative Reduction (%)                                                     -9.1%         
          p-value                                                                    0.010         
      VIS1+2                                                                                       
        n                                                   91                        87           
        Adjusted Mean (SE)                            35.752 (0.558)            39.505 (0.561)     
          Adjusted Mean 95% CI                       (34.650, 36.853)          (38.399, 40.611)    
          Adjusted Mean (95% CI)                  35.752 (34.650, 36.853)   39.505 (38.399, 40.611)
        Difference in Adjusted Means (SE)                                        3.753 (0.792)     
          Difference in Adjusted Means 95% CI                                   (2.191, 5.316)     
          Difference in Adjusted Means (95% CI)                              3.753 (2.191, 5.316)  
          Relative Reduction (%)                                                    -10.5%         
          p-value                                                                   <0.001         

---

    Code
      result_one_sided_less
    Output
                                                            PBO                       TRT          
                                                          (N=105)                   (N=95)         
      —————————————————————————————————————————————————————————————————————————————————————————————
      VIS1                                                                                         
        n                                                   68                        66           
        Adjusted Mean (SE)                            33.332 (0.755)            37.106 (0.763)     
          Adjusted Mean 95% CI                       (31.839, 34.825)          (35.599, 38.613)    
          Adjusted Mean (95% CI)                  33.332 (31.839, 34.825)   37.106 (35.599, 38.613)
        Difference in Adjusted Means (SE)                                        3.774 (1.074)     
          Difference in Adjusted Means 95% CI                                   (1.651, 5.897)     
          Difference in Adjusted Means (95% CI)                              3.774 (1.651, 5.897)  
          Relative Reduction (%)                                                    -11.3%         
          p-value                                                                   >0.999         
      VIS2                                                                                         
        n                                                   69                        71           
        Adjusted Mean (SE)                            38.171 (0.612)            41.904 (0.602)     
          Adjusted Mean 95% CI                       (36.963, 39.380)          (40.713, 43.094)    
          Adjusted Mean (95% CI)                  38.171 (36.963, 39.380)   41.904 (40.713, 43.094)
        Difference in Adjusted Means (SE)                                        3.732 (0.859)     
          Difference in Adjusted Means 95% CI                                   (2.035, 5.430)     
          Difference in Adjusted Means (95% CI)                              3.732 (2.035, 5.430)  
          Relative Reduction (%)                                                     -9.8%         
          p-value                                                                   >0.999         
      VIS3                                                                                         
        n                                                   71                        58           
        Adjusted Mean (SE)                            43.674 (0.462)            46.755 (0.509)     
          Adjusted Mean 95% CI                       (42.760, 44.588)          (45.748, 47.761)    
          Adjusted Mean (95% CI)                  43.674 (42.760, 44.588)   46.755 (45.748, 47.761)
        Difference in Adjusted Means (SE)                                        3.081 (0.690)     
          Difference in Adjusted Means 95% CI                                   (1.716, 4.445)     
          Difference in Adjusted Means (95% CI)                              3.081 (1.716, 4.445)  
          Relative Reduction (%)                                                     -7.1%         
          p-value                                                                   >0.999         
      VIS4                                                                                         
        n                                                   67                        67           
        Adjusted Mean (SE)                            48.386 (1.189)            52.784 (1.188)     
          Adjusted Mean 95% CI                       (46.035, 50.737)          (50.435, 55.134)    
          Adjusted Mean (95% CI)                  48.386 (46.035, 50.737)   52.784 (50.435, 55.134)
        Difference in Adjusted Means (SE)                                        4.398 (1.681)     
          Difference in Adjusted Means 95% CI                                   (1.074, 7.722)     
          Difference in Adjusted Means (95% CI)                              4.398 (1.074, 7.722)  
          Relative Reduction (%)                                                     -9.1%         
          p-value                                                                    0.995         
      VIS1+2                                                                                       
        n                                                   91                        87           
        Adjusted Mean (SE)                            35.752 (0.558)            39.505 (0.561)     
          Adjusted Mean 95% CI                       (34.650, 36.853)          (38.399, 40.611)    
          Adjusted Mean (95% CI)                  35.752 (34.650, 36.853)   39.505 (38.399, 40.611)
        Difference in Adjusted Means (SE)                                        3.753 (0.792)     
          Difference in Adjusted Means 95% CI                                   (2.191, 5.316)     
          Difference in Adjusted Means (95% CI)                              3.753 (2.191, 5.316)  
          Relative Reduction (%)                                                    -10.5%         
          p-value                                                                   >0.999         

---

    Code
      result_one_sided_greater
    Output
                                                            PBO                       TRT          
                                                          (N=105)                   (N=95)         
      —————————————————————————————————————————————————————————————————————————————————————————————
      VIS1                                                                                         
        n                                                   68                        66           
        Adjusted Mean (SE)                            33.332 (0.755)            37.106 (0.763)     
          Adjusted Mean 95% CI                       (31.839, 34.825)          (35.599, 38.613)    
          Adjusted Mean (95% CI)                  33.332 (31.839, 34.825)   37.106 (35.599, 38.613)
        Difference in Adjusted Means (SE)                                        3.774 (1.074)     
          Difference in Adjusted Means 95% CI                                   (1.651, 5.897)     
          Difference in Adjusted Means (95% CI)                              3.774 (1.651, 5.897)  
          Relative Reduction (%)                                                    -11.3%         
          p-value                                                                   <0.001         
      VIS2                                                                                         
        n                                                   69                        71           
        Adjusted Mean (SE)                            38.171 (0.612)            41.904 (0.602)     
          Adjusted Mean 95% CI                       (36.963, 39.380)          (40.713, 43.094)    
          Adjusted Mean (95% CI)                  38.171 (36.963, 39.380)   41.904 (40.713, 43.094)
        Difference in Adjusted Means (SE)                                        3.732 (0.859)     
          Difference in Adjusted Means 95% CI                                   (2.035, 5.430)     
          Difference in Adjusted Means (95% CI)                              3.732 (2.035, 5.430)  
          Relative Reduction (%)                                                     -9.8%         
          p-value                                                                   <0.001         
      VIS3                                                                                         
        n                                                   71                        58           
        Adjusted Mean (SE)                            43.674 (0.462)            46.755 (0.509)     
          Adjusted Mean 95% CI                       (42.760, 44.588)          (45.748, 47.761)    
          Adjusted Mean (95% CI)                  43.674 (42.760, 44.588)   46.755 (45.748, 47.761)
        Difference in Adjusted Means (SE)                                        3.081 (0.690)     
          Difference in Adjusted Means 95% CI                                   (1.716, 4.445)     
          Difference in Adjusted Means (95% CI)                              3.081 (1.716, 4.445)  
          Relative Reduction (%)                                                     -7.1%         
          p-value                                                                   <0.001         
      VIS4                                                                                         
        n                                                   67                        67           
        Adjusted Mean (SE)                            48.386 (1.189)            52.784 (1.188)     
          Adjusted Mean 95% CI                       (46.035, 50.737)          (50.435, 55.134)    
          Adjusted Mean (95% CI)                  48.386 (46.035, 50.737)   52.784 (50.435, 55.134)
        Difference in Adjusted Means (SE)                                        4.398 (1.681)     
          Difference in Adjusted Means 95% CI                                   (1.074, 7.722)     
          Difference in Adjusted Means (95% CI)                              4.398 (1.074, 7.722)  
          Relative Reduction (%)                                                     -9.1%         
          p-value                                                                    0.005         
      VIS1+2                                                                                       
        n                                                   91                        87           
        Adjusted Mean (SE)                            35.752 (0.558)            39.505 (0.561)     
          Adjusted Mean 95% CI                       (34.650, 36.853)          (38.399, 40.611)    
          Adjusted Mean (95% CI)                  35.752 (34.650, 36.853)   39.505 (38.399, 40.611)
        Difference in Adjusted Means (SE)                                        3.753 (0.792)     
          Difference in Adjusted Means 95% CI                                   (2.191, 5.316)     
          Difference in Adjusted Means (95% CI)                              3.753 (2.191, 5.316)  
          Relative Reduction (%)                                                    -10.5%         
          p-value                                                                   <0.001         

# a_lsmeans works well together with subgroup variable

    Code
      result
    Output
                                                              PBO                       TRT          
                                                            (N=105)                   (N=95)         
      ———————————————————————————————————————————————————————————————————————————————————————————————
      Male                                                                                           
        VIS1                                                                                         
          n                                                   30                        32           
          Adjusted Mean (SE)                            31.245 (1.116)            37.258 (1.089)     
            Adjusted Mean 95% CI                       (29.039, 33.450)          (35.104, 39.412)    
            Adjusted Mean (95% CI)                  31.245 (29.039, 33.450)   37.258 (35.104, 39.412)
          Difference in Adjusted Means (SE)                                        6.014 (1.561)     
            Difference in Adjusted Means 95% CI                                   (2.929, 9.098)     
            Difference in Adjusted Means (95% CI)                              6.014 (2.929, 9.098)  
            Relative Reduction (%)                                                    -19.2%         
            p-value                                                                   <0.001         
        VIS2                                                                                         
          n                                                   35                        30           
          Adjusted Mean (SE)                            38.209 (0.841)            43.467 (0.898)     
            Adjusted Mean 95% CI                       (36.548, 39.871)          (41.691, 45.242)    
            Adjusted Mean (95% CI)                  38.209 (36.548, 39.871)   43.467 (41.691, 45.242)
          Difference in Adjusted Means (SE)                                        5.258 (1.232)     
            Difference in Adjusted Means 95% CI                                   (2.822, 7.693)     
            Difference in Adjusted Means (95% CI)                              5.258 (2.822, 7.693)  
            Relative Reduction (%)                                                    -13.8%         
            p-value                                                                   <0.001         
        VIS3                                                                                         
          n                                                   35                        23           
          Adjusted Mean (SE)                            42.884 (0.652)            46.861 (0.799)     
            Adjusted Mean 95% CI                       (41.593, 44.175)          (45.279, 48.443)    
            Adjusted Mean (95% CI)                  42.884 (41.593, 44.175)   46.861 (45.279, 48.443)
          Difference in Adjusted Means (SE)                                        3.977 (1.036)     
            Difference in Adjusted Means 95% CI                                   (1.926, 6.027)     
            Difference in Adjusted Means (95% CI)                              3.977 (1.926, 6.027)  
            Relative Reduction (%)                                                     -9.3%         
            p-value                                                                   <0.001         
        VIS4                                                                                         
          n                                                   33                        31           
          Adjusted Mean (SE)                            47.511 (1.707)            52.571 (1.759)     
            Adjusted Mean 95% CI                       (44.134, 50.888)          (49.091, 56.050)    
            Adjusted Mean (95% CI)                  47.511 (44.134, 50.888)   52.571 (49.091, 56.050)
          Difference in Adjusted Means (SE)                                        5.059 (2.451)     
            Difference in Adjusted Means 95% CI                                   (0.211, 9.908)     
            Difference in Adjusted Means (95% CI)                              5.059 (0.211, 9.908)  
            Relative Reduction (%)                                                    -10.6%         
            p-value                                                                    0.041         
      Female                                                                                         
        VIS1                                                                                         
          n                                                   38                        34           
          Adjusted Mean (SE)                            35.046 (1.004)            37.103 (1.047)     
            Adjusted Mean 95% CI                       (33.062, 37.030)          (35.035, 39.172)    
            Adjusted Mean (95% CI)                  35.046 (33.062, 37.030)   37.103 (35.035, 39.172)
          Difference in Adjusted Means (SE)                                        2.058 (1.451)     
            Difference in Adjusted Means 95% CI                                   (-0.810, 4.926)    
            Difference in Adjusted Means (95% CI)                              2.058 (-0.810, 4.926) 
            Relative Reduction (%)                                                     -5.9%         
            p-value                                                                    0.158         
        VIS2                                                                                         
          n                                                   34                        41           
          Adjusted Mean (SE)                            38.044 (0.847)            40.788 (0.777)     
            Adjusted Mean 95% CI                       (36.371, 39.717)          (39.252, 42.325)    
            Adjusted Mean (95% CI)                  38.044 (36.371, 39.717)   40.788 (39.252, 42.325)
          Difference in Adjusted Means (SE)                                        2.744 (1.149)     
            Difference in Adjusted Means 95% CI                                   (0.473, 5.015)     
            Difference in Adjusted Means (95% CI)                              2.744 (0.473, 5.015)  
            Relative Reduction (%)                                                     -7.2%         
            p-value                                                                    0.018         
        VIS3                                                                                         
          n                                                   36                        35           
          Adjusted Mean (SE)                            44.499 (0.647)            46.792 (0.649)     
            Adjusted Mean 95% CI                       (43.219, 45.778)          (45.507, 48.076)    
            Adjusted Mean (95% CI)                  44.499 (43.219, 45.778)   46.792 (45.507, 48.076)
          Difference in Adjusted Means (SE)                                        2.293 (0.918)     
            Difference in Adjusted Means 95% CI                                   (0.476, 4.109)     
            Difference in Adjusted Means (95% CI)                              2.293 (0.476, 4.109)  
            Relative Reduction (%)                                                     -5.2%         
            p-value                                                                    0.014         
        VIS4                                                                                         
          n                                                   34                        36           
          Adjusted Mean (SE)                            49.177 (1.680)            52.965 (1.632)     
            Adjusted Mean 95% CI                       (45.854, 52.499)          (49.737, 56.193)    
            Adjusted Mean (95% CI)                  49.177 (45.854, 52.499)   52.965 (49.737, 56.193)
          Difference in Adjusted Means (SE)                                        3.788 (2.342)     
            Difference in Adjusted Means 95% CI                                   (-0.845, 8.421)    
            Difference in Adjusted Means (95% CI)                              3.788 (-0.845, 8.421) 
            Relative Reduction (%)                                                     -7.7%         
            p-value                                                                    0.108         

