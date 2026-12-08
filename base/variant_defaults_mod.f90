!=================================================!
!   Default configurations for the single model   !
!=================================================!
!   Each row keeps the native extents, initializer and checked bindings
!   together. An omitted specific has no implementation in that default.
!   The table is consulted once, before any model or keyword code runs.
module VARIANT_DEFAULTS_MOD
  use MISIN0_FAMILY_MOD, only: MISIN0_FAMILY
  use MISINT_FAMILY_MOD, only: MISINT_FAMILY
  use MISIN_FAMILY_MOD, only: MISIN_FAMILY, MISKEY_FAMILY
  use MISTOE_FAMILY_MOD, only: MISTOE_FAMILY
  use VARCFG_MOD, only: SET_VARIANT_CONFIG
  use NATIVE_EXTENTS_MOD
  use BADIST_CR_MOD, only: BADIST_CR
  use BADIST_MOD, only: BADIST_BIND, BADIST_IFACE
  use BADIST_NE_MOD, only: BADIST_NE
  use BALMOD_CS_MOD, only: BALMOD_CS
  use BALMOD_LS_MOD, only: BALMOD_LS
  use BALMOD_MOD, only: BALMOD_ARGS3_BIND, BALMOD_ARGS3_IFACE, BALMOD_ARGS6_BIND, BALMOD_ARGS6_IFACE
  use BALMOD_NE_MOD, only: BALMOD_NE
  use BALMOD_ON_MOD, only: BALMOD_ON
  use BFVOL_FAMILY_MOD, only: BFVOL_FAMILY
  use BFVOL_LS_MOD, only: BFVOL_LS
  use BFVOL_MOD, only: BFVOL_BIND, BFVOL_IFACE
  use BFVOL_VBASE_MOD, only: BFVOL_VBASE
  use BRATIO_AK_MOD, only: BRATIO_AK
  use BRATIO_BM_MOD, only: BRATIO_BM
  use BRATIO_CA_MOD, only: BRATIO_CA
  use BRATIO_CI_MOD, only: BRATIO_CI
  use BRATIO_CR_MOD, only: BRATIO_CR
  use BRATIO_EC_MOD, only: BRATIO_EC
  use BRATIO_KT_MOD, only: BRATIO_KT
  use BRATIO_LS_MOD, only: BRATIO_LS
  use BRATIO_MOD, only: BRATIO_BIND, BRATIO_IFACE
  use BRATIO_NC_MOD, only: BRATIO_NC
  use BRATIO_ON_MOD, only: BRATIO_ON
  use BRATIO_PN_MOD, only: BRATIO_PN
  use BRATIO_SN_MOD, only: BRATIO_SN
  use BRATIO_SO_MOD, only: BRATIO_SO
  use BRATIO_TT_MOD, only: BRATIO_TT
  use BRATIO_UT_MOD, only: BRATIO_UT
  use BRATIO_VBASE_MOD, only: BRATIO_VBASE
  use BRATIO_WC_MOD, only: BRATIO_WC
  use BRATIO_WS_MOD, only: BRATIO_WS
  use CCFCAL_AK_MOD, only: CCFCAL_AK
  use CCFCAL_BC_MOD, only: CCFCAL_BC
  use CCFCAL_BM_MOD, only: CCFCAL_BM
  use CCFCAL_CA_MOD, only: CCFCAL_CA
  use CCFCAL_CI_MOD, only: CCFCAL_CI
  use CCFCAL_CR_MOD, only: CCFCAL_CR
  use CCFCAL_EC_MOD, only: CCFCAL_EC
  use CCFCAL_EM_MOD, only: CCFCAL_EM
  use CCFCAL_IE_MOD, only: CCFCAL_IE
  use CCFCAL_KT_MOD, only: CCFCAL_KT
  use CCFCAL_LS_MOD, only: CCFCAL_LS
  use CCFCAL_MOD, only: CCFCAL_BIND, CCFCAL_IFACE
  use CCFCAL_NC_MOD, only: CCFCAL_NC
  use CCFCAL_PN_MOD, only: CCFCAL_PN
  use CCFCAL_SO_MOD, only: CCFCAL_SO
  use CCFCAL_TT_MOD, only: CCFCAL_TT
  use CCFCAL_UT_MOD, only: CCFCAL_UT
  use CCFCAL_WC_MOD, only: CCFCAL_WC
  use CCFCAL_WS_MOD, only: CCFCAL_WS
  use CFTOPK_FAMILY_MOD, only: CFTOPK_FAMILY
  use CFTOPK_MOD, only: CFTOPK_BIND, CFTOPK_IFACE
  use CFVOL_BC_MOD, only: CFVOL_BC
  use CFVOL_FAMILY_MOD, only: CFVOL_FAMILY
  use CFVOL_LS_MOD, only: CFVOL_LS
  use CFVOL_MOD, only: CFVOL_BIND, CFVOL_IFACE
  use CLAUESTB_BASE_MOD, only: CLAUESTB_BASE, CLSPVIAB_BASE
  use CLGMULT_BASE_MOD, only: CLGMULT_BASE
  use CLINIT_BASE_MOD, only: CLINIT_BASE
  use CLIN_BASE_MOD, only: CLIN_BASE, CLKEY_BASE
  use CLMAXDEN_BASE_MOD, only: CLMAXDEN_BASE
  use CLMORTS_BASE_MOD, only: CLMORTS_BASE
  use CLPUT_BASE_MOD, only: CLACTV_BASE, CLGET_BASE, CLPUT_BASE, CLSETACTV_BASE
  use CROWN_AK_MOD, only: CRCONS_AK, CROWN_AK
  use CROWN_BC_MOD, only: CRCONS_BC, CROWN_BC
  use CROWN_CI_MOD, only: CRCONS_CI, CROWN_CI
  use CROWN_CR_MOD, only: CRCONS_CR, CROWN_CR
  use CROWN_FAMILY_MOD, only: CRCONS_FAMILY, CROWN_FAMILY
  use CROWN_IE_MOD, only: CRCONS_IE, CROWN_IE
  use CROWN_MOD, only: CRCONS_BIND, CRCONS_IFACE, CROWN_BIND, CROWN_IFACE
  use CROWN_WS_MOD, only: CRCONS_WS, CROWN_WS
  use CUTSTK_CR_MOD, only: AUTSTK_CR, CLSSTK_CR
  use CUTSTK_FAMILY_MOD, only: AUTSTK_FAMILY, CLSSTK_FAMILY
  use CUTSTK_IE_MOD, only: AUTSTK_IE, CLSSTK_IE
  use CUTSTK_MOD, only: AUTSTK_BIND, AUTSTK_IFACE, CLSSTK_BIND, CLSSTK_IFACE
  use CUTSTK_NE_MOD, only: AUTSTK_NE, CLSSTK_NE
  use CVBROW_VCOVR_MOD, only: CVBROW_VCOVR
  use CVCNOP_COVR_MOD, only: CVCNOP_COVR
  use CVGET_PG_MOD, only: CVGET_PG
  use CVGO_COVR_MOD, only: CVGO_COVR
  use CVINIT_COVR_MOD, only: CVINIT_COVR
  use CVIN_COVR_MOD, only: CVIN_COVR, CVKEY_COVR
  use CVOUT_COVR_MOD, only: CVOUT_COVR
  use CVPUT_PG_MOD, only: CVPUT_PG
  use CWCALC_LS_MOD, only: CWCALC_LS
  use CWCALC_MOD, only: CWCALC_BIND, CWCALC_IFACE
  use CWCALC_VIE_MOD, only: CWCALC_VIE
  use DBSFMPF_FAMILY_MOD, only: DBSFMPF_FAMILY
  use DBSFMPF_MOD, only: DBSFMPF_BIND, DBSFMPF_IFACE
  use DBSSTANDIN_FAMILY_MOD, only: DBSSTANDIN_FAMILY
  use DBSSTANDIN_MOD, only: DBSSTANDIN_BIND, DBSSTANDIN_IFACE
  use DBSSUMRY_METRIC_MOD, only: DBSSUMRY2_METRIC, DBSSUMRY_METRIC
  use DBSSUMRY_MOD, only: DBSSUMRY2_BIND, DBSSUMRY2_IFACE, DBSSUMRY_ARGS28_BIND, DBSSUMRY_ARGS28_IFACE, &
       &DBSSUMRY_ARGS30_BIND, DBSSUMRY_ARGS30_IFACE
  use DBSSUMRY_VDBSQLITE_MOD, only: DBSSUMRY2_VDBSQLITE, DBSSUMRY_VDBSQLITE
  use DGBND_IE_MOD, only: DGBND_IE
  use DGBND_MOD, only: DGBND_BIND, DGBND_IFACE
  use DGBND_ON_MOD, only: DGBND_ON
  use DGBND_SN_MOD, only: DGBND_SN
  use DGBND_WC_MOD, only: DGBND_WC
  use DGBND_WS_MOD, only: DGBND_WS
  use DISPATCH_MOD, only: 
  use DISPLY_FAMILY_MOD, only: DISPLY_FAMILY
  use DISPLY_MOD, only: DISPLY_BIND, DISPLY_IFACE
  use DUBSCR_AK_MOD, only: DUBSCR_AK
  use DUBSCR_BC_MOD, only: DUBSCR_BC
  use DUBSCR_BM_MOD, only: DUBSCR_BM
  use DUBSCR_CA_MOD, only: DUBSCR_CA
  use DUBSCR_CI_MOD, only: DUBSCR_CI
  use DUBSCR_CR_MOD, only: DUBSCR_CR
  use DUBSCR_EC_MOD, only: DUBSCR_EC
  use DUBSCR_EM_MOD, only: DUBSCR_EM
  use DUBSCR_IE_MOD, only: DUBSCR_IE
  use DUBSCR_KT_MOD, only: DUBSCR_KT
  use DUBSCR_MOD, only: DUBSCR_ARGS2_BIND, DUBSCR_ARGS2_IFACE, DUBSCR_ARGS5_BIND, DUBSCR_ARGS5_IFACE, &
       &DUBSCR_ARGS6_BIND, DUBSCR_ARGS6_IFACE, DUBSCR_ARGS8_BC_BIND, DUBSCR_ARGS8_BC_IFACE, DUBSCR_ARGS8_BIND, &
       &DUBSCR_ARGS8_IFACE
  use DUBSCR_NC_MOD, only: DUBSCR_NC
  use DUBSCR_SN_MOD, only: DUBSCR_SN
  use DUBSCR_SO_MOD, only: DUBSCR_SO
  use DUBSCR_TT_MOD, only: DUBSCR_TT
  use DUBSCR_UT_MOD, only: DUBSCR_UT
  use DUBSCR_WC_MOD, only: DUBSCR_WC
  use DUBSCR_WS_MOD, only: DUBSCR_WS
  use DUNN_IE_MOD, only: DUNN_IE
  use DUNN_MOD, only: DUNN_BIND, DUNN_IFACE, GETDUNN_BIND, GETDUNN_IFACE
  use DUNN_ON_MOD, only: DUNN_ON
  use DUNN_SO_MOD, only: DUNN_SO
  use DUNN_VBASE_MOD, only: DUNN_VBASE, GETDUNN_VBASE
  use DUNN_WS_MOD, only: DUNN_WS, GETDUNN_WS
  use ECCALC_ECON_MOD, only: ECCALC_ECON
  use ECHARV_ECON_MOD, only: ECHARV_ECON
  use ECINIT_ECON_MOD, only: ECINIT_ECON
  use ECIN_ECON_MOD, only: ECIN_ECON, ECKEY_ECON
  use ECNGET_PG_MOD, only: ECNGET_PG
  use ECNPUT_PG_MOD, only: ECNPUT_PG
  use ECOCLS_FAMILY_MOD, only: ECOCLS_FAMILY
  use ECOCLS_MOD, only: ECOCLS_BIND, ECOCLS_IFACE
  use ECSETP_ECON_MOD, only: ECSETP_ECON
  use ECSTATUS_ECON_MOD, only: ECSTATUS_ECON, GETISPRETENDACTIVE_ECON
  use ECVOL_ECON_MOD, only: ECVOL_ECON
  use ESADVH_AK_MOD, only: ESADVH_AK
  use ESADVH_CI_MOD, only: ESADVH_CI
  use ESADVH_EM_MOD, only: ESADVH_EM
  use ESADVH_IE_MOD, only: ESADVH_IE
  use ESADVH_KT_MOD, only: ESADVH_KT
  use ESADVH_MOD, only: ESADVH_ARGS7_BIND, ESADVH_ARGS7_IFACE, ESADVH_ARGS9_BIND, ESADVH_ARGS9_IFACE
  use ESDLAY_AK_MOD, only: ESDLAY_AK
  use ESDLAY_EM_MOD, only: ESDLAY_EM
  use ESDLAY_MOD, only: ESDLAY_BIND, ESDLAY_IFACE
  use ESDLAY_VBASE_MOD, only: ESDLAY_VBASE
  use ESFIXH_FAMILY_MOD, only: ESFIXH_FAMILY
  use ESFIXH_MOD, only: ESFIXH_BIND, ESFIXH_IFACE
  use ESGENT_FAMILY_MOD, only: ESGENT_FAMILY
  use ESGENT_MOD, only: ESGENT_BIND, ESGENT_IFACE
  use ESINIT_FAMILY_MOD, only: ESEZCR_FAMILY, ESINIT_FAMILY
  use ESINIT_MOD, only: ESEZCR_BIND, ESEZCR_IFACE, ESINIT_BIND, ESINIT_IFACE
  use ESIN_FAMILY_MOD, only: ESIN_FAMILY, ESKEY_FAMILY, ESNOAU_FAMILY
  use ESIN_MOD, only: ESIN_BIND, ESIN_IFACE, ESKEY_BIND, ESKEY_IFACE, ESNOAU_BIND, ESNOAU_IFACE
  use ESMSGS_FAMILY_MOD, only: ESMSGS_FAMILY
  use ESMSGS_MOD, only: ESMSGS_BIND, ESMSGS_IFACE
  use ESNSPE_AK_MOD, only: ESNSPE_AK
  use ESNSPE_ESTB_MOD, only: ESNSPE_ESTB
  use ESNSPE_MOD, only: ESNSPE_ARGS5_AK_BIND, ESNSPE_ARGS5_AK_IFACE, ESNSPE_ARGS5_BIND, ESNSPE_ARGS5_IFACE
  use ESNUTR_FAMILY_MOD, only: ESNUTR_FAMILY
  use ESNUTR_MOD, only: ESNUTR_BIND, ESNUTR_IFACE
  use ESOUT_FAMILY_MOD, only: ESOUT_FAMILY
  use ESOUT_MOD, only: ESOUT_BIND, ESOUT_IFACE
  use ESPADV_AK_MOD, only: ESPADV_AK
  use ESPADV_CI_MOD, only: ESPADV_CI
  use ESPADV_FAMILY_MOD, only: ESPADV_FAMILY
  use ESPADV_MOD, only: ESPADV_ARGS0_BIND, ESPADV_ARGS0_IFACE, ESPADV_ARGS1_BIND, ESPADV_ARGS1_IFACE
  use ESPREP_AK_MOD, only: ESPREP_AK
  use ESPREP_ESTB_MOD, only: ESPREP_ESTB
  use ESPREP_MOD, only: ESPREP_ARGS3_BIND, ESPREP_ARGS3_IFACE, ESPREP_ARGS4_BIND, ESPREP_ARGS4_IFACE
  use ESPREP_STRP_MOD, only: ESPREP_STRP
  use ESPSUB_AK_MOD, only: ESPSUB_AK
  use ESPSUB_EM_MOD, only: ESPSUB_EM
  use ESPSUB_ESTB_MOD, only: ESPSUB_ESTB
  use ESPSUB_MOD, only: ESPSUB_ARGS0_BIND, ESPSUB_ARGS0_IFACE, ESPSUB_ARGS1_BIND, ESPSUB_ARGS1_IFACE
  use ESPXCS_AK_MOD, only: ESPXCS_AK
  use ESPXCS_EM_MOD, only: ESPXCS_EM
  use ESPXCS_ESTB_MOD, only: ESPXCS_ESTB
  use ESPXCS_MOD, only: ESPXCS_ARGS0_BIND, ESPXCS_ARGS0_IFACE, ESPXCS_ARGS1_BIND, ESPXCS_ARGS1_IFACE
  use ESSPRT_MOD, only: ASSPTN_BIND, ASSPTN_IFACE, ESASID_BIND, ESASID_IFACE, ESSPRT_ARGS4_BIND, &
       &ESSPRT_ARGS4_IFACE, ESSPRT_ARGS5_BIND, ESSPRT_ARGS5_IFACE, NSPREC_BIND, NSPREC_IFACE, SPRTHT_BIND, &
       &SPRTHT_IFACE
  use ESSPRT_VESTB_MOD, only: ASSPTN_VESTB, ESASID_VESTB, ESSPRT_VESTB, NSPREC_VESTB, SPRTHT_VESTB
  use ESSPRT_VSTRP_MOD, only: ASSPTN_VSTRP, ESASID_VSTRP, ESSPRT_VSTRP, NSPREC_VSTRP, SPRTHT_VSTRP
  use ESSUBH_AK_MOD, only: ESSUBH_AK
  use ESSUBH_FAMILY_MOD, only: ESSUBH_FAMILY, ESSUBH_SITE_FAMILY
  use ESSUBH_CA_MOD, only: ESSUBH_CA
  use ESSUBH_CI_MOD, only: ESSUBH_CI
  use ESSUBH_EM_MOD, only: ESSUBH_EM
  use ESSUBH_MOD, only: ESSUBH_ARGS11_BIND, ESSUBH_ARGS11_IFACE, ESSUBH_ARGS7_BIND, ESSUBH_ARGS7_IFACE, &
       &ESSUBH_ARGS9_BIND, ESSUBH_ARGS9_IFACE
  use ESSUBH_SN_MOD, only: ESSUBH_SN
  use ESSUBH_SO_MOD, only: ESSUBH_SO
  use ESSUBH_WC_MOD, only: ESSUBH_WC
  use ESSUBH_WS_MOD, only: ESSUBH_WS
  use ESTAB_AK_MOD, only: ESTAB_AK
  use ESTAB_ESTB_MOD, only: ESTAB_ESTB
  use ESTAB_LS_MOD, only: ESTAB_LS
  use ESTAB_MOD, only: ESTAB_BIND, ESTAB_IFACE
  use ESTAB_STRP_MOD, only: ESTAB_STRP
  use ESTIME_AK_MOD, only: ESTIME_AK
  use ESTIME_ESTB_MOD, only: ESTIME_ESTB
  use ESTIME_MOD, only: ESTIME_ARGS0_BIND, ESTIME_ARGS0_IFACE, ESTIME_ARGS2_BIND, ESTIME_ARGS2_IFACE
  use ESTOCK_AK_MOD, only: ESTOCK_AK
  use ESTOCK_ESTB_MOD, only: ESTOCK_ESTB
  use ESTOCK_MOD, only: ESTOCK_ARGS5_BIND, ESTOCK_ARGS5_IFACE, ESTOCK_ARGS6_BIND, ESTOCK_ARGS6_IFACE
  use ESTPP_AK_MOD, only: ESTPP_AK
  use ESTPP_ESTB_MOD, only: ESTPP_ESTB
  use ESTPP_MOD, only: ESTPP_ARGS2_BIND, ESTPP_ARGS2_IFACE, ESTPP_ARGS5_BIND, ESTPP_ARGS5_IFACE
  use ESUCKR_FAMILY_MOD, only: ESUCKR_FAMILY
  use ESUCKR_MOD, only: ESUCKR_BIND, ESUCKR_IFACE
  use ESXCSH_AK_MOD, only: ESXCSH_AK
  use ESXCSH_CI_MOD, only: ESXCSH_CI
  use ESXCSH_EM_MOD, only: ESXCSH_EM
  use ESXCSH_IE_MOD, only: ESXCSH_IE
  use ESXCSH_KT_MOD, only: ESXCSH_KT
  use ESXCSH_MOD, only: ESXCSH_ARGS5_BIND, ESXCSH_ARGS5_IFACE, ESXCSH_ARGS6_BIND, ESXCSH_ARGS6_IFACE
  use EXCFIM_MOD, only: FMCANC_BIND, FMCANC_IFACE, FMCFIM_BIND, FMCFIM_IFACE
  use EXCFIM_STUB_MOD, only: FMCANC_STUB, FMCFIM_STUB
  use EXCLIM_MOD, only: CLACTV_BIND, CLACTV_IFACE, CLAUESTB_BIND, CLAUESTB_IFACE, CLGET_BIND, CLGET_IFACE, &
       &CLGMULT_BIND, CLGMULT_IFACE, CLINIT_BIND, CLINIT_IFACE, CLIN_BIND, CLIN_IFACE, CLKEY_BIND, CLKEY_IFACE, &
       &CLMAXDEN_BIND, CLMAXDEN_IFACE, CLMORTS_BIND, CLMORTS_IFACE, CLPUT_BIND, CLPUT_IFACE, CLSETACTV_BIND, &
       &CLSETACTV_IFACE, CLSPVIAB_BIND, CLSPVIAB_IFACE
  use EXCLIM_STUB_MOD, only: CLACTV_STUB, CLAUESTB_STUB, CLGET_STUB, CLGMULT_STUB, CLINIT_STUB, CLIN_STUB, &
       &CLKEY_STUB, CLMAXDEN_STUB, CLMORTS_STUB, CLPUT_STUB, CLSETACTV_STUB, CLSPVIAB_STUB
  use EXCOV_MOD, only: CVBROW_BIND, CVBROW_IFACE, CVCNOP_BIND, CVCNOP_IFACE, CVGET_BIND, CVGET_IFACE, CVGO_BIND, &
       &CVGO_IFACE, CVINIT_BIND, CVINIT_IFACE, CVIN_BIND, CVIN_IFACE, CVKEY_BIND, CVKEY_IFACE, CVOUT_BIND, &
       &CVOUT_IFACE, CVPUT_BIND, CVPUT_IFACE
  use EXCOV_STUB_MOD, only: CVBROW_STUB, CVCNOP_STUB, CVGET_STUB, CVGO_STUB, CVINIT_STUB, CVIN_STUB, CVKEY_STUB, &
       &CVOUT_STUB, CVPUT_STUB
  use EXECON_MOD, only: ECCALC_BIND, ECCALC_IFACE, ECHARV_BIND, ECHARV_IFACE, ECINIT_BIND, ECINIT_IFACE, ECIN_BIND, &
       &ECIN_IFACE, ECKEY_BIND, ECKEY_IFACE, ECNGET_BIND, ECNGET_IFACE, ECNPUT_BIND, ECNPUT_IFACE, ECSETP_BIND, &
       &ECSETP_IFACE, ECSTATUS_BIND, ECSTATUS_IFACE, ECVOL_BIND, ECVOL_IFACE, GETISPRETENDACTIVE_BIND, &
       &GETISPRETENDACTIVE_IFACE
  use EXECON_STUB_MOD, only: ECCALC_STUB, ECHARV_STUB, ECINIT_STUB, ECIN_STUB, ECKEY_STUB, ECNGET_STUB, &
       &ECNPUT_STUB, ECSETP_STUB, ECSTATUS_STUB, ECVOL_STUB, GETISPRETENDACTIVE_STUB
  use EXFERT_MOD, only: FFERT_BIND, FFERT_IFACE, FFIN_BIND, FFIN_IFACE
  use EXFERT_STUB_MOD, only: FFERT_STUB, FFIN_STUB
  use EXMIST_MOD, only: MISACT_BIND, MISACT_IFACE, MISCNT_BIND, MISCNT_IFACE, MISCPF_BIND, MISCPF_IFACE, &
       &MISDAM_BIND, MISDAM_IFACE, MISDGF_BIND, MISDGF_IFACE, MISGET_BIND, MISGET_IFACE, MISHGF_BIND, MISHGF_IFACE, &
       &MISIN0_BIND, MISIN0_IFACE, MISINF_BIND, MISINF_IFACE, MISINT_BIND, MISINT_IFACE, MISIN_BIND, MISIN_IFACE, &
       &MISKEY_BIND, MISKEY_IFACE, MISMRT_BIND, MISMRT_IFACE, MISPRT_BIND, MISPRT_IFACE, MISPUTZ_BIND, &
       &MISPUTZ_IFACE, MISPUT_BIND, MISPUT_IFACE, MISRAN_BIND, MISRAN_IFACE, MISTOE_BIND, MISTOE_IFACE, &
       &MSCHGET_BIND, MSCHGET_IFACE, MSCHPUT_BIND, MSCHPUT_IFACE, MSPPGT_BIND, MSPPGT_IFACE, MSPPPT_BIND, &
       &MSPPPT_IFACE
  use EXMIST_STUB_MOD, only: MISACT_STUB, MISCNT_STUB, MISCPF_STUB, MISDAM_STUB, MISDGF_STUB, MISGET_STUB, &
       &MISHGF_STUB, MISIN0_STUB, MISINF_STUB, MISINT_STUB, MISIN_STUB, MISKEY_STUB, MISMRT_STUB, MISPRT_STUB, &
       &MISPUTZ_STUB, MISPUT_STUB, MISRAN_STUB, MISTOE_STUB, MSCHGET_STUB, MSCHPUT_STUB, MSPPGT_STUB, MSPPPT_STUB
  use EXORGANON_MOD, only: GETORGV_BIND, GETORGV_IFACE, ORGTAB_BIND, ORGTAB_IFACE, ORGTRIP_BIND, ORGTRIP_IFACE, &
       &ORIN_BIND, ORIN_IFACE
  use EXORGANON_STUB_MOD, only: GETORGV_STUB, ORGTAB_STUB, ORGTRIP_STUB, ORIN_STUB
  use EXRD_MOD, only: RDATV_BIND, RDATV_IFACE, RDCMPR_BIND, RDCMPR_IFACE, RDDAM_BIND, RDDAM_IFACE, RDESCP_BIND, &
       &RDESCP_IFACE, RDESIN_BIND, RDESIN_IFACE, RDESTB_BIND, RDESTB_IFACE, RDINIT_BIND, RDINIT_IFACE, RDIN_BIND, &
       &RDIN_IFACE, RDKEY_BIND, RDKEY_IFACE, RDMN1_BIND, RDMN1_IFACE, RDMN2_BIND, RDMN2_IFACE, RDPPGT_BIND, &
       &RDPPGT_IFACE, RDPPPT_BIND, RDPPPT_IFACE, RDPRIN_BIND, RDPRIN_IFACE, RDPR_BIND, RDPR_IFACE, RDSTR_BIND, &
       &RDSTR_IFACE, RDTDEL_BIND, RDTDEL_IFACE, RDTREG_BIND, RDTREG_IFACE, RDTRES_BIND, RDTRES_IFACE, RDTRIP_BIND, &
       &RDTRIP_IFACE, RDTRP_BIND, RDTRP_IFACE
  use EXRD_STUB_MOD, only: RDATV_STUB, RDCMPR_STUB, RDDAM_STUB, RDESCP_STUB, RDESIN_STUB, RDESTB_STUB, RDINIT_STUB, &
       &RDIN_STUB, RDKEY_STUB, RDMN1_STUB, RDMN2_STUB, RDPPGT_STUB, RDPPPT_STUB, RDPRIN_STUB, RDPR_STUB, &
       &RDSTR_STUB, RDTDEL_STUB, RDTREG_STUB, RDTRES_STUB, RDTRIP_STUB, RDTRP_STUB
  use FFERT_BASE_MOD, only: FFERT_BASE
  use FFIN_BASE_MOD, only: FFIN_BASE
  use FINDAG_AK_MOD, only: FINDAG_AK
  use FINDAG_BM_MOD, only: FINDAG_BM
  use FINDAG_CA_MOD, only: FINDAG_CA
  use FINDAG_CI_MOD, only: FINDAG_CI
  use FINDAG_CR_MOD, only: FINDAG_CR
  use FINDAG_CS_MOD, only: FINDAG_CS
  use FINDAG_EC_MOD, only: FINDAG_EC
  use FINDAG_EM_MOD, only: FINDAG_EM
  use FINDAG_IE_MOD, only: FINDAG_IE
  use FINDAG_KT_MOD, only: FINDAG_KT
  use FINDAG_MOD, only: FINDAG_BIND, FINDAG_IFACE
  use FINDAG_NC_MOD, only: FINDAG_NC
  use FINDAG_NE_MOD, only: FINDAG_NE
  use FINDAG_ON_MOD, only: FINDAG_ON
  use FINDAG_SN_MOD, only: FINDAG_SN
  use FINDAG_SO_MOD, only: FINDAG_SO
  use FINDAG_TT_MOD, only: FINDAG_TT
  use FINDAG_UT_MOD, only: FINDAG_UT
  use FINDAG_WC_MOD, only: FINDAG_WC
  use FINDAG_WS_MOD, only: FINDAG_WS
  use FMCANC_BC_MOD, only: FMCANC_BC
  use FMCBA_CA_MOD, only: FMCBA_CA, SNGCOE_CA
  use FMCBA_FAMILY_MOD, only: FMCBA_FAMILY, PNFGS_FAMILY, PNWET_FAMILY, SNGCOE_FAMILY
  use FMCBA_MOD, only: FMCBA_BIND, FMCBA_IFACE, PNFGS_BIND, PNFGS_IFACE, PNWET_BIND, PNWET_IFACE, SNGCOE_BIND, &
       &SNGCOE_IFACE
  use FMCBA_SN_MOD, only: FMCBA_SN, SNGCOE_SN
  use FMCBA_SO_MOD, only: FMCBA_SO, SNGCOE_SO
  use FMCFIM_BC_MOD, only: FMCFIM_BC
  use FMCFMD_AK_MOD, only: FMCFMD_AK
  use FMCFMD_BASE_MOD, only: FMCFMD_BASE
  use FMCFMD_BM_MOD, only: FMCFMD_BM
  use FMCFMD_CA_MOD, only: FMCFMD_CA
  use FMCFMD_CI_MOD, only: FMCFMD_CI
  use FMCFMD_CS_MOD, only: FMCFMD_CS
  use FMCFMD_EC_MOD, only: FMCFMD_EC
  use FMCFMD_EM_MOD, only: FMCFMD_EM
  use FMCFMD_IE_MOD, only: FMCFMD_IE
  use FMCFMD_LS_MOD, only: FMCFMD_LS
  use FMCFMD_MOD, only: FMCFMD_BIND, FMCFMD_IFACE
  use FMCFMD_NC_MOD, only: FMCFMD_NC
  use FMCFMD_SO_MOD, only: FMCFMD_SO
  use FMCFMD_VUT_MOD, only: FMCFMD_VUT
  use FMCFMD_WS_MOD, only: FMCFMD_WS
  use FMCONS_BC_MOD, only: FMCONS_BC
  use FMCONS_IE_MOD, only: FMCONS_IE
  use FMCONS_MOD, only: FMCONS_BIND, FMCONS_IFACE
  use FMCONS_SO_MOD, only: FMCONS_SO
  use FMCROWW_FAMILY_MOD, only: FMCROWW_FAMILY
  use FMCROWW_MOD, only: FMCROWW_BIND, FMCROWW_IFACE
  use FMCROW_BASE_MOD, only: FMCROW_BASE
  use FMCROW_FAMILY_MOD, only: FMCROW_FAMILY
  use FMCROW_MOD, only: FMCROW_BIND, FMCROW_IFACE
  use FMCROW_VBASE_MOD, only: FMCROW_VBASE
  use FMFOUT_MOD, only: FMFOUT_BIND, FMFOUT_IFACE
  use FMFOUT_FAMILY_MOD, only: FMFOUT_FAMILY
  use FMIN_FAMILY_MOD, only: FMIN_FAMILY, FMKEYDMP_FAMILY, FMKEYRDR_FAMILY, FMKEY_FAMILY
  use FMIN_MOD, only: FMIN_BIND, FMIN_IFACE, FMKEYDMP_BIND, FMKEYDMP_IFACE, FMKEYRDR_BIND, FMKEYRDR_IFACE, &
       &FMKEY_BIND, FMKEY_IFACE
  use FMPOFL_FAMILY_MOD, only: FMPOFL_FAMILY, FMPOFL_FMPTRH_FAMILY, FMPOFL_NPROB_FAMILY
  use FMPOFL_MOD, only: FMPOFL_BIND, FMPOFL_FMPTRH_BIND, FMPOFL_FMPTRH_IFACE, FMPOFL_IFACE, FMPOFL_NPROB_BIND, &
       &FMPOFL_NPROB_IFACE
  use FMSFALL_FAMILY_MOD, only: FMSFALL_FAMILY
  use FMSFALL_MOD, only: FMSFALL_BIND, FMSFALL_IFACE
  use FMSFALL_SO_MOD, only: FMSFALL_SO
  use FMSFALL_VUT_MOD, only: FMSFALL_VUT
  use FMSOUT_FAMILY_MOD, only: FMSOUT_FAMILY
  use FMSOUT_MOD, only: FMSOUT_BIND, FMSOUT_IFACE
  use FMSVOL_BASE_MOD, only: FMSVL2_BASE, FMSVOL_BASE
  use FMSVOL_BC_MOD, only: FMSVL2_BC, FMSVOL_BC
  use FMSVOL_MOD, only: FMSVL2_BIND, FMSVL2_IFACE, FMSVOL_BIND, FMSVOL_IFACE
  use FMVINIT_FAMILY_MOD, only: FMVINIT_FAMILY
  use FMVINIT_MOD, only: FMVINIT_BIND, FMVINIT_IFACE
  use FMVINIT_SO_MOD, only: FMVINIT_SO
  use FNDAG_CR_MOD, only: FNDAG_CR
  use FNDAG_MOD, only: FNDAG_ARGS5_BIND, FNDAG_ARGS5_IFACE, FNDAG_ARGS7_BIND, FNDAG_ARGS7_IFACE
  use FNDAG_UT_MOD, only: FNDAG_UT
  use FORKOD_AK_MOD, only: FORKOD_AK
  use FORKOD_BC_MOD, only: FORKOD_BC
  use FORKOD_FAMILY_MOD, only: FORKOD_FAMILY
  use FORKOD_KT_MOD, only: FORKOD_KT
  use FORKOD_MOD, only: FORKOD_BIND, FORKOD_IFACE
  use FORKOD_SN_MOD, only: FORKOD_SN
  use FORMCL_BASE_MOD, only: FORMCL_BASE
  use FORMCL_FAMILY_MOD, only: FORMCL_FAMILY
  use FORMCL_MOD, only: FORMCL_BIND, FORMCL_IFACE
  use FVSSTD_FAMILY_MOD, only: FVSSTD_FAMILY
  use FVSSTD_MOD, only: FVSSTD_BIND, FVSSTD_IFACE
  use FVSVOL_VVOLUME_MOD, only: NATCRS_VVOLUME, OBFVOL_VVOLUME, OCFVOL_VVOLUME
  use GETORGV_ORGANON_MOD, only: GETORGV_ORGANON
  use GRINIT_FAMILY_MOD, only: GRINIT_FAMILY
  use GRINIT_MOD, only: GRINIT_BIND, GRINIT_IFACE
  use HABTYP_AK_MOD, only: HABTYP_AK
  use HABTYP_BC_MOD, only: HABTYP_BC
  use HABTYP_CI_MOD, only: HABTYP_CI
  use HABTYP_CR_MOD, only: HABTYP_CR
  use HABTYP_EM_MOD, only: HABTYP_EM
  use HABTYP_FAMILY_MOD, only: HABTYP_FAMILY
  use HABTYP_IE_MOD, only: HABTYP_IE
  use HABTYP_KT_MOD, only: HABTYP_KT
  use HABTYP_MOD, only: HABTYP_LEN10_BIND, HABTYP_LEN10_IFACE, HABTYP_LEN20_BIND, HABTYP_LEN20_IFACE
  use HABTYP_SN_MOD, only: HABTYP_SN
  use HTCALC_AK_MOD, only: HTCALC_AK
  use HTCALC_BM_MOD, only: HTCALC_BM
  use HTCALC_CA_MOD, only: HTCALC_CA
  use HTCALC_EC_MOD, only: HTCALC_EC
  use HTCALC_LS_MOD, only: HTCALC_LS
  use HTCALC_MOD, only: HTCALC_ARGS11_BIND, HTCALC_ARGS11_IFACE, HTCALC_ARGS14_BIND, HTCALC_ARGS14_IFACE, &
       &HTCALC_ARGS6_BIND, HTCALC_ARGS6_IFACE, HTCALC_ARGS7_BIND, HTCALC_ARGS7_IFACE, HTCALC_ARGS8_BIND, &
       &HTCALC_ARGS8_IFACE
  use HTCALC_NC_MOD, only: HTCALC_NC
  use HTCALC_ON_MOD, only: HTCALC_ON
  use HTCALC_PN_MOD, only: HTCALC_PN
  use HTCALC_SN_MOD, only: HTCALC_SN
  use HTCALC_SO_MOD, only: HTCALC_SO
  use HTCALC_WC_MOD, only: HTCALC_WC
  use HTCALC_WS_MOD, only: HTCALC_WS
  use HTDBH_BM_MOD, only: HTDBH_BM
  use HTDBH_CA_MOD, only: HTDBH_CA
  use HTDBH_CS_MOD, only: HTDBH_CS
  use HTDBH_EC_MOD, only: HTDBH_EC
  use HTDBH_LS_MOD, only: HTDBH_LS
  use HTDBH_MOD, only: HTDBH_BIND, HTDBH_IFACE
  use HTDBH_NC_MOD, only: HTDBH_NC
  use HTDBH_NE_MOD, only: HTDBH_NE
  use HTDBH_PN_MOD, only: HTDBH_PN
  use HTDBH_SN_MOD, only: HTDBH_SN
  use HTDBH_SO_MOD, only: HTDBH_SO
  use HTDBH_STUB_MOD, only: HTDBH_STUB
  use HTDBH_WC_MOD, only: HTDBH_WC
  use HTDBH_WS_MOD, only: HTDBH_WS
  use HTGF_AK_MOD, only: HTCONS_AK, HTGF_AK
  use HTGF_BC_MOD, only: HTCONS_BC, HTGF_BC
  use HTGF_BM_MOD, only: HTCONS_BM, HTGF_BM
  use HTGF_CA_MOD, only: HTCONS_CA, HTGF_CA
  use HTGF_CI_MOD, only: HTCONS_CI, HTGF_CI
  use HTGF_CR_MOD, only: HTCONS_CR, HTGF_CR
  use HTGF_EC_MOD, only: HTCONS_EC, HTGF_EC
  use HTGF_EM_MOD, only: HTCONS_EM, HTGF_EM
  use HTGF_IE_MOD, only: HTCONS_IE, HTGF_IE
  use HTGF_KT_MOD, only: HTCONS_KT, HTGF_KT
  use HTGF_LS_MOD, only: HTCONS_LS, HTGF_LS
  use HTGF_MOD, only: HTCONS_BIND, HTCONS_IFACE, HTGF_BIND, HTGF_IFACE
  use HTGF_NC_MOD, only: HTCONS_NC, HTGF_NC
  use HTGF_OC_MOD, only: HTCONS_OC, HTGF_OC
  use HTGF_ON_MOD, only: HTCONS_ON, HTGF_ON
  use HTGF_OP_MOD, only: HTCONS_OP, HTGF_OP
  use HTGF_SN_MOD, only: HTCONS_SN, HTGF_SN
  use HTGF_SO_MOD, only: HTCONS_SO, HTGF_SO
  use HTGF_TT_MOD, only: HTCONS_TT, HTGF_TT
  use HTGF_UT_MOD, only: HTCONS_UT, HTGF_UT
  use HTGF_WC_MOD, only: HTCONS_WC, HTGF_WC
  use HTGF_WS_MOD, only: HTCONS_WS, HTGF_WS
  use INITRE_MOD, only: INITRE_BIND, INITRE_IFACE
  use INITRE_FAMILY_MOD, only: INITRE_FAMILY
  use LOGS_EM_MOD, only: LOGS_EM
  use LOGS_FAMILY_MOD, only: LOGS_FAMILY
  use LOGS_MOD, only: LOGS_ARGS10_BIND, LOGS_ARGS10_IFACE, LOGS_ARGS7_BIND, LOGS_ARGS7_IFACE
  use LOGS_NC_MOD, only: LOGS_NC
  use MAICAL_AK_MOD, only: MAICAL_AK
  use MAICAL_BM_MOD, only: MAICAL_BM
  use MAICAL_CR_MOD, only: MAICAL_CR
  use MAICAL_FAMILY_MOD, only: MAICAL_FAMILY
  use MAICAL_MOD, only: MAICAL_BIND, MAICAL_IFACE
  use MISACT_MISTOE_MOD, only: MISACT_MISTOE
  use MISCNT_MISTOE_MOD, only: MISCNT_MISTOE
  use MISCPF_MISTOE_MOD, only: MISCPF_MISTOE
  use MISDAM_BC_MOD, only: MISDAM_BC
  use MISDAM_MISTOE_MOD, only: MISDAM_MISTOE
  use MISDGF_MISTOE_MOD, only: MISDGF_MISTOE
  use MISGET_MISTOE_MOD, only: MISGET_MISTOE
  use MISHGF_MISTOE_MOD, only: MISHGF_MISTOE
  use MISINF_MISTOE_MOD, only: MISINF_MISTOE
  use MISINT_CR_MOD, only: MISINT_CR
  use MISMRT_MISTOE_MOD, only: MISMRT_MISTOE
  use MISPRT_FAMILY_MOD, only: MISPRT_FAMILY
  use MISPUTZ_BC_MOD, only: MISPUTZ_BC, MISPUT_BC
  use MISPUTZ_MISTOE_MOD, only: MISPUTZ_MISTOE, MISPUT_MISTOE
  use MISRAN_MISTOE_MOD, only: MISRAN_MISTOE
  use MORTS_AK_MOD, only: MORCON_AK, MORTS_AK
  use MORTS_MOD, only: MORCON_BIND, MORCON_IFACE, MORTS_BIND, MORTS_IFACE
  use MORTS_VBASE_MOD, only: MORCON_VBASE, MORTS_VBASE
  use MSPPGT_MISTOE_MOD, only: MSCHGET_MISTOE, MSPPGT_MISTOE
  use MSPPPT_MISTOE_MOD, only: MSCHPUT_MISTOE, MSPPPT_MISTOE
  use NATCRS_MOD, only: NATCRS_ARGS13_BIND, NATCRS_ARGS13_IFACE, NATCRS_BIND, NATCRS_IFACE, OBFVOL_BIND, OBFVOL_IFACE, OCFVOL_BIND, &
       &OCFVOL_IFACE
  use NBOLT_FAMILY_MOD, only: NBOLT_FAMILY
  use NBOLT_MOD, only: NBOLT_BIND, NBOLT_IFACE
  use ORGTAB_VORGANON_MOD, only: ORGTAB_VORGANON
  use ORGTRIP_ORGANON_MOD, only: ORGTRIP_ORGANON
  use ORIN_VORGANON_MOD, only: ORIN_VORGANON
  use PVREF1_FAMILY_MOD, only: PVREF1_FAMILY
  use PVREF1_IE_MOD, only: PVREF1_IE
  use PVREF1_MOD, only: PVREF1_ARGS3_BIND, PVREF1_ARGS3_IFACE, PVREF1_ARGS6_BIND, PVREF1_ARGS6_IFACE
  use PVREF4_CI_MOD, only: PVREF4_CI
  use PVREF4_MOD, only: PVREF4_ARGS3_BIND, PVREF4_ARGS3_IFACE, PVREF4_ARGS4_BIND, PVREF4_ARGS4_IFACE
  use PVREF4_UT_MOD, only: PVREF4_UT
  use R6CRWD_BC_MOD, only: R6CRWD_BC
  use R6CRWD_MOD, only: R6CRWD_BIND, R6CRWD_IFACE
  use R6CRWD_VSO_MOD, only: R6CRWD_VSO
  use RCON_EM_MOD, only: RCON_EM
  use RCON_IE_MOD, only: RCON_IE
  use RCON_MOD, only: RCON_BIND, RCON_IFACE
  use RDATV_RD_MOD, only: RDATV_RD
  use RDCMPR_RD_MOD, only: RDCMPR_RD
  use RDDAM_RD_MOD, only: RDDAM_RD
  use RDESCP_RD_MOD, only: RDESCP_RD
  use RDESIN_RD_MOD, only: RDESIN_RD
  use RDESTB_RD_MOD, only: RDESTB_RD
  use RDINIT_RD_MOD, only: RDINIT_RD
  use RDIN_RD_MOD, only: RDIN_RD, RDKEY_RD
  use RDMN1_RD_MOD, only: RDMN1_RD
  use RDMN2_RD_MOD, only: RDMN2_RD
  use RDPPGT_RD_MOD, only: RDPPGT_RD
  use RDPPPT_RD_MOD, only: RDPPPT_RD
  use RDPRIN_RD_MOD, only: RDPRIN_RD
  use RDPR_RD_MOD, only: RDPR_RD
  use RDSTR_RD_MOD, only: RDSTR_RD
  use RDTDEL_RD_MOD, only: RDTDEL_RD
  use RDTREG_RD_MOD, only: RDTREG_RD
  use RDTRES_RD_MOD, only: RDTRES_RD
  use RDTRIP_RD_MOD, only: RDTRIP_RD
  use RDTRP_RD_MOD, only: RDTRP_RD
  use SICHG_CA_MOD, only: SICHG_CA
  use SICHG_FAMILY_MOD, only: SICHG_FAMILY
  use SICHG_MOD, only: SICHG_ARGS3_BIND, SICHG_ARGS3_IFACE, SICHG_ARGS4_BIND, SICHG_ARGS4_IFACE
  use SICHG_NC_MOD, only: SICHG_NC
  use SITSET_AK_MOD, only: SITSET_AK
  use SITSET_BC_MOD, only: SITSET_BC
  use SITSET_BM_MOD, only: SITSET_BM
  use SITSET_CA_MOD, only: SITSET_CA
  use SITSET_CI_MOD, only: SITSET_CI
  use SITSET_CR_MOD, only: SITSET_CR
  use SITSET_CS_MOD, only: SITSET_CS
  use SITSET_EC_MOD, only: SITSET_EC
  use SITSET_EM_MOD, only: SITSET_EM
  use SITSET_IE_MOD, only: SITSET_IE
  use SITSET_KT_MOD, only: SITSET_KT
  use SITSET_LS_MOD, only: SITSET_LS
  use SITSET_MOD, only: SITSET_BIND, SITSET_IFACE
  use SITSET_NC_MOD, only: SITSET_NC
  use SITSET_NE_MOD, only: SITSET_NE
  use SITSET_OC_MOD, only: SITSET_OC
  use SITSET_ON_MOD, only: SITSET_ON
  use SITSET_OP_MOD, only: SITSET_OP
  use SITSET_PN_MOD, only: SITSET_PN
  use SITSET_SN_MOD, only: SITSET_SN
  use SITSET_SO_MOD, only: SITSET_SO
  use SITSET_TT_MOD, only: SITSET_TT
  use SITSET_UT_MOD, only: SITSET_UT
  use SITSET_WC_MOD, only: SITSET_WC
  use SITSET_WS_MOD, only: SITSET_WS
  use SMDGF_EM_MOD, only: SMDGF_EM
  use SMDGF_MOD, only: SMDGF_BIND, SMDGF_IFACE
  use SMDGF_TT_MOD, only: SMDGF_TT
  use SMHTGF_BM_MOD, only: SMHTGF_BM
  use SMHTGF_CA_MOD, only: SMHTGF_CA
  use SMHTGF_CI_MOD, only: SMHTGF_CI
  use SMHTGF_EC_MOD, only: SMHTGF_EC
  use SMHTGF_EM_MOD, only: SMHTGF_EM
  use SMHTGF_MOD, only: SMHTGF_ARGS10_BIND, SMHTGF_ARGS10_IFACE, SMHTGF_ARGS11_BIND, SMHTGF_ARGS11_IFACE, &
       &SMHTGF_ARGS5_BIND, SMHTGF_ARGS5_IFACE, SMHTGF_ARGS7_BIND, SMHTGF_ARGS7_IFACE, SMHTGF_ARGS8_BIND, &
       &SMHTGF_ARGS8_EC_BIND, SMHTGF_ARGS8_EC_IFACE, SMHTGF_ARGS8_IFACE, SMHTGF_ARGS9_BIND, SMHTGF_ARGS9_IFACE
  use SMHTGF_SO_MOD, only: SMHTGF_SO
  use SMHTGF_TT_MOD, only: SMHTGF_TT
  use SMHTGF_WS_MOD, only: SMHTGF_WS
  use SPCTRN_BC_MOD, only: SPCTRN_BC
  use SPCTRN_MOD, only: SPCTRN_BIND, SPCTRN_IFACE
  use SPCTRN_ON_MOD, only: SPCTRN_ON
  use SPCTRN_VIE_MOD, only: SPCTRN_VIE
  use SPCTRN_VLS_MOD, only: SPCTRN_VLS
  use SUMOUT_FAMILY_MOD, only: SUMOUT_FAMILY
  use SUMOUT_MOD, only: SUMOUT_BIND, SUMOUT_IFACE
  use VARMRT_FAMILY_MOD, only: VARMRT_FAMILY
  use VARMRT_MOD, only: VARMRT_ARGS3_BIND, VARMRT_ARGS3_IFACE, VARMRT_ARGS4_BIND, VARMRT_ARGS4_IFACE
  use VARMRT_ON_MOD, only: VARMRT_ON
  use VARVOL_ON_MOD, only: NATCRS_ON, OBFVOL_ON, OCFVOL_ON
  use VOLEQDEF_BC_MOD, only: VOLEQDEF_BC
  use VOLEQDEF_MOD, only: VOLEQDEF_BIND, VOLEQDEF_IFACE
  use VOLEQDEF_NVEL_MOD, only: VOLEQDEF_NVEL
  use VOLS_BC_MOD, only: VOLS_BC
  use VOLS_FAMILY_MOD, only: VOLS_FAMILY
  use VOLS_MOD, only: VOLS_BIND, VOLS_IFACE
  use VOLS_ON_MOD, only: VOLS_ON

  implicit none
  private
  public :: INITIALIZE_VARIANT, KNOWN_VARIANT

  abstract interface
    subroutine INITIALIZER()
    end subroutine INITIALIZER
  end interface

  type :: VARIANT_DEFAULT
    integer :: species, trees, plots, sprouting, forests
    logical :: metric, climate, cover, economics, fertilization
    logical :: mistletoe, organon, root_disease, canadian_fire
    procedure(INITIALIZER), pointer, nopass :: initialize => null()
    procedure(ASSPTN_IFACE), pointer, nopass :: ASSPTN => null()
    procedure(AUTSTK_IFACE), pointer, nopass :: AUTSTK => null()
    procedure(BADIST_IFACE), pointer, nopass :: BADIST => null()
    procedure(BALMOD_ARGS3_IFACE), pointer, nopass :: BALMOD_ARGS3 => null()
    procedure(BALMOD_ARGS6_IFACE), pointer, nopass :: BALMOD_ARGS6 => null()
    procedure(BFVOL_IFACE), pointer, nopass :: BFVOL => null()
    procedure(BRATIO_IFACE), pointer, nopass :: BRATIO => null()
    procedure(CCFCAL_IFACE), pointer, nopass :: CCFCAL => null()
    procedure(CFTOPK_IFACE), pointer, nopass :: CFTOPK => null()
    procedure(CFVOL_IFACE), pointer, nopass :: CFVOL => null()
    procedure(CLACTV_IFACE), pointer, nopass :: CLACTV => null()
    procedure(CLAUESTB_IFACE), pointer, nopass :: CLAUESTB => null()
    procedure(CLGET_IFACE), pointer, nopass :: CLGET => null()
    procedure(CLGMULT_IFACE), pointer, nopass :: CLGMULT => null()
    procedure(CLIN_IFACE), pointer, nopass :: CLIN => null()
    procedure(CLINIT_IFACE), pointer, nopass :: CLINIT => null()
    procedure(CLKEY_IFACE), pointer, nopass :: CLKEY => null()
    procedure(CLMAXDEN_IFACE), pointer, nopass :: CLMAXDEN => null()
    procedure(CLMORTS_IFACE), pointer, nopass :: CLMORTS => null()
    procedure(CLPUT_IFACE), pointer, nopass :: CLPUT => null()
    procedure(CLSETACTV_IFACE), pointer, nopass :: CLSETACTV => null()
    procedure(CLSPVIAB_IFACE), pointer, nopass :: CLSPVIAB => null()
    procedure(CLSSTK_IFACE), pointer, nopass :: CLSSTK => null()
    procedure(CRCONS_IFACE), pointer, nopass :: CRCONS => null()
    procedure(CROWN_IFACE), pointer, nopass :: CROWN => null()
    procedure(CVBROW_IFACE), pointer, nopass :: CVBROW => null()
    procedure(CVCNOP_IFACE), pointer, nopass :: CVCNOP => null()
    procedure(CVGET_IFACE), pointer, nopass :: CVGET => null()
    procedure(CVGO_IFACE), pointer, nopass :: CVGO => null()
    procedure(CVIN_IFACE), pointer, nopass :: CVIN => null()
    procedure(CVINIT_IFACE), pointer, nopass :: CVINIT => null()
    procedure(CVKEY_IFACE), pointer, nopass :: CVKEY => null()
    procedure(CVOUT_IFACE), pointer, nopass :: CVOUT => null()
    procedure(CVPUT_IFACE), pointer, nopass :: CVPUT => null()
    procedure(CWCALC_IFACE), pointer, nopass :: CWCALC => null()
    procedure(DBSFMPF_IFACE), pointer, nopass :: DBSFMPF => null()
    procedure(DBSSTANDIN_IFACE), pointer, nopass :: DBSSTANDIN => null()
    procedure(DBSSUMRY2_IFACE), pointer, nopass :: DBSSUMRY2 => null()
    procedure(DBSSUMRY_ARGS28_IFACE), pointer, nopass :: DBSSUMRY_ARGS28 => null()
    procedure(DBSSUMRY_ARGS30_IFACE), pointer, nopass :: DBSSUMRY_ARGS30 => null()
    procedure(DGBND_IFACE), pointer, nopass :: DGBND => null()
    procedure(DISPLY_IFACE), pointer, nopass :: DISPLY => null()
    procedure(DUBSCR_ARGS2_IFACE), pointer, nopass :: DUBSCR_ARGS2 => null()
    procedure(DUBSCR_ARGS5_IFACE), pointer, nopass :: DUBSCR_ARGS5 => null()
    procedure(DUBSCR_ARGS6_IFACE), pointer, nopass :: DUBSCR_ARGS6 => null()
    procedure(DUBSCR_ARGS8_IFACE), pointer, nopass :: DUBSCR_ARGS8 => null()
    procedure(DUBSCR_ARGS8_BC_IFACE), pointer, nopass :: DUBSCR_ARGS8_BC => null()
    procedure(DUNN_IFACE), pointer, nopass :: DUNN => null()
    procedure(ECCALC_IFACE), pointer, nopass :: ECCALC => null()
    procedure(ECHARV_IFACE), pointer, nopass :: ECHARV => null()
    procedure(ECIN_IFACE), pointer, nopass :: ECIN => null()
    procedure(ECINIT_IFACE), pointer, nopass :: ECINIT => null()
    procedure(ECKEY_IFACE), pointer, nopass :: ECKEY => null()
    procedure(ECNGET_IFACE), pointer, nopass :: ECNGET => null()
    procedure(ECNPUT_IFACE), pointer, nopass :: ECNPUT => null()
    procedure(ECOCLS_IFACE), pointer, nopass :: ECOCLS => null()
    procedure(ECSETP_IFACE), pointer, nopass :: ECSETP => null()
    procedure(ECSTATUS_IFACE), pointer, nopass :: ECSTATUS => null()
    procedure(ECVOL_IFACE), pointer, nopass :: ECVOL => null()
    procedure(ESADVH_ARGS7_IFACE), pointer, nopass :: ESADVH_ARGS7 => null()
    procedure(ESADVH_ARGS9_IFACE), pointer, nopass :: ESADVH_ARGS9 => null()
    procedure(ESASID_IFACE), pointer, nopass :: ESASID => null()
    procedure(ESDLAY_IFACE), pointer, nopass :: ESDLAY => null()
    procedure(ESEZCR_IFACE), pointer, nopass :: ESEZCR => null()
    procedure(ESFIXH_IFACE), pointer, nopass :: ESFIXH => null()
    procedure(ESGENT_IFACE), pointer, nopass :: ESGENT => null()
    procedure(ESIN_IFACE), pointer, nopass :: ESIN => null()
    procedure(ESINIT_IFACE), pointer, nopass :: ESINIT => null()
    procedure(ESKEY_IFACE), pointer, nopass :: ESKEY => null()
    procedure(ESMSGS_IFACE), pointer, nopass :: ESMSGS => null()
    procedure(ESNOAU_IFACE), pointer, nopass :: ESNOAU => null()
    procedure(ESNSPE_ARGS5_IFACE), pointer, nopass :: ESNSPE_ARGS5 => null()
    procedure(ESNSPE_ARGS5_AK_IFACE), pointer, nopass :: ESNSPE_ARGS5_AK => null()
    procedure(ESNUTR_IFACE), pointer, nopass :: ESNUTR => null()
    procedure(ESOUT_IFACE), pointer, nopass :: ESOUT => null()
    procedure(ESPADV_ARGS0_IFACE), pointer, nopass :: ESPADV_ARGS0 => null()
    procedure(ESPADV_ARGS1_IFACE), pointer, nopass :: ESPADV_ARGS1 => null()
    procedure(ESPREP_ARGS3_IFACE), pointer, nopass :: ESPREP_ARGS3 => null()
    procedure(ESPREP_ARGS4_IFACE), pointer, nopass :: ESPREP_ARGS4 => null()
    procedure(ESPSUB_ARGS0_IFACE), pointer, nopass :: ESPSUB_ARGS0 => null()
    procedure(ESPSUB_ARGS1_IFACE), pointer, nopass :: ESPSUB_ARGS1 => null()
    procedure(ESPXCS_ARGS0_IFACE), pointer, nopass :: ESPXCS_ARGS0 => null()
    procedure(ESPXCS_ARGS1_IFACE), pointer, nopass :: ESPXCS_ARGS1 => null()
    procedure(ESSPRT_ARGS4_IFACE), pointer, nopass :: ESSPRT_ARGS4 => null()
    procedure(ESSPRT_ARGS5_IFACE), pointer, nopass :: ESSPRT_ARGS5 => null()
    procedure(ESSUBH_ARGS11_IFACE), pointer, nopass :: ESSUBH_ARGS11 => null()
    procedure(ESSUBH_ARGS7_IFACE), pointer, nopass :: ESSUBH_ARGS7 => null()
    procedure(ESSUBH_ARGS9_IFACE), pointer, nopass :: ESSUBH_ARGS9 => null()
    procedure(ESTAB_IFACE), pointer, nopass :: ESTAB => null()
    procedure(ESTIME_ARGS0_IFACE), pointer, nopass :: ESTIME_ARGS0 => null()
    procedure(ESTIME_ARGS2_IFACE), pointer, nopass :: ESTIME_ARGS2 => null()
    procedure(ESTOCK_ARGS5_IFACE), pointer, nopass :: ESTOCK_ARGS5 => null()
    procedure(ESTOCK_ARGS6_IFACE), pointer, nopass :: ESTOCK_ARGS6 => null()
    procedure(ESTPP_ARGS2_IFACE), pointer, nopass :: ESTPP_ARGS2 => null()
    procedure(ESTPP_ARGS5_IFACE), pointer, nopass :: ESTPP_ARGS5 => null()
    procedure(ESUCKR_IFACE), pointer, nopass :: ESUCKR => null()
    procedure(ESXCSH_ARGS5_IFACE), pointer, nopass :: ESXCSH_ARGS5 => null()
    procedure(ESXCSH_ARGS6_IFACE), pointer, nopass :: ESXCSH_ARGS6 => null()
    procedure(FFERT_IFACE), pointer, nopass :: FFERT => null()
    procedure(FFIN_IFACE), pointer, nopass :: FFIN => null()
    procedure(FINDAG_IFACE), pointer, nopass :: FINDAG => null()
    procedure(FMCANC_IFACE), pointer, nopass :: FMCANC => null()
    procedure(FMCBA_IFACE), pointer, nopass :: FMCBA => null()
    procedure(FMCFIM_IFACE), pointer, nopass :: FMCFIM => null()
    procedure(FMCFMD_IFACE), pointer, nopass :: FMCFMD => null()
    procedure(FMCONS_IFACE), pointer, nopass :: FMCONS => null()
    procedure(FMCROW_IFACE), pointer, nopass :: FMCROW => null()
    procedure(FMCROWW_IFACE), pointer, nopass :: FMCROWW => null()
    procedure(FMFOUT_IFACE), pointer, nopass :: FMFOUT => null()
    procedure(FMIN_IFACE), pointer, nopass :: FMIN => null()
    procedure(FMKEY_IFACE), pointer, nopass :: FMKEY => null()
    procedure(FMKEYDMP_IFACE), pointer, nopass :: FMKEYDMP => null()
    procedure(FMKEYRDR_IFACE), pointer, nopass :: FMKEYRDR => null()
    procedure(FMPOFL_IFACE), pointer, nopass :: FMPOFL => null()
    procedure(FMPOFL_FMPTRH_IFACE), pointer, nopass :: FMPOFL_FMPTRH => null()
    procedure(FMPOFL_NPROB_IFACE), pointer, nopass :: FMPOFL_NPROB => null()
    procedure(FMSFALL_IFACE), pointer, nopass :: FMSFALL => null()
    procedure(FMSOUT_IFACE), pointer, nopass :: FMSOUT => null()
    procedure(FMSVL2_IFACE), pointer, nopass :: FMSVL2 => null()
    procedure(FMSVOL_IFACE), pointer, nopass :: FMSVOL => null()
    procedure(FMVINIT_IFACE), pointer, nopass :: FMVINIT => null()
    procedure(FNDAG_ARGS5_IFACE), pointer, nopass :: FNDAG_ARGS5 => null()
    procedure(FNDAG_ARGS7_IFACE), pointer, nopass :: FNDAG_ARGS7 => null()
    procedure(FORKOD_IFACE), pointer, nopass :: FORKOD => null()
    procedure(FORMCL_IFACE), pointer, nopass :: FORMCL => null()
    procedure(FVSSTD_IFACE), pointer, nopass :: FVSSTD => null()
    procedure(GETDUNN_IFACE), pointer, nopass :: GETDUNN => null()
    procedure(GETISPRETENDACTIVE_IFACE), pointer, nopass :: GETISPRETENDACTIVE => null()
    procedure(GETORGV_IFACE), pointer, nopass :: GETORGV => null()
    procedure(GRINIT_IFACE), pointer, nopass :: GRINIT => null()
    procedure(HABTYP_LEN10_IFACE), pointer, nopass :: HABTYP_LEN10 => null()
    procedure(HABTYP_LEN20_IFACE), pointer, nopass :: HABTYP_LEN20 => null()
    procedure(HTCALC_ARGS11_IFACE), pointer, nopass :: HTCALC_ARGS11 => null()
    procedure(HTCALC_ARGS14_IFACE), pointer, nopass :: HTCALC_ARGS14 => null()
    procedure(HTCALC_ARGS6_IFACE), pointer, nopass :: HTCALC_ARGS6 => null()
    procedure(HTCALC_ARGS7_IFACE), pointer, nopass :: HTCALC_ARGS7 => null()
    procedure(HTCALC_ARGS8_IFACE), pointer, nopass :: HTCALC_ARGS8 => null()
    procedure(HTCONS_IFACE), pointer, nopass :: HTCONS => null()
    procedure(HTDBH_IFACE), pointer, nopass :: HTDBH => null()
    procedure(HTGF_IFACE), pointer, nopass :: HTGF => null()
    procedure(INITRE_IFACE), pointer, nopass :: INITRE => null()
    procedure(LOGS_ARGS10_IFACE), pointer, nopass :: LOGS_ARGS10 => null()
    procedure(LOGS_ARGS7_IFACE), pointer, nopass :: LOGS_ARGS7 => null()
    procedure(MAICAL_IFACE), pointer, nopass :: MAICAL => null()
    procedure(MISACT_IFACE), pointer, nopass :: MISACT => null()
    procedure(MISCNT_IFACE), pointer, nopass :: MISCNT => null()
    procedure(MISCPF_IFACE), pointer, nopass :: MISCPF => null()
    procedure(MISDAM_IFACE), pointer, nopass :: MISDAM => null()
    procedure(MISDGF_IFACE), pointer, nopass :: MISDGF => null()
    procedure(MISGET_IFACE), pointer, nopass :: MISGET => null()
    procedure(MISHGF_IFACE), pointer, nopass :: MISHGF => null()
    procedure(MISIN_IFACE), pointer, nopass :: MISIN => null()
    procedure(MISIN0_IFACE), pointer, nopass :: MISIN0 => null()
    procedure(MISINF_IFACE), pointer, nopass :: MISINF => null()
    procedure(MISINT_IFACE), pointer, nopass :: MISINT => null()
    procedure(MISKEY_IFACE), pointer, nopass :: MISKEY => null()
    procedure(MISMRT_IFACE), pointer, nopass :: MISMRT => null()
    procedure(MISPRT_IFACE), pointer, nopass :: MISPRT => null()
    procedure(MISPUT_IFACE), pointer, nopass :: MISPUT => null()
    procedure(MISPUTZ_IFACE), pointer, nopass :: MISPUTZ => null()
    procedure(MISRAN_IFACE), pointer, nopass :: MISRAN => null()
    procedure(MISTOE_IFACE), pointer, nopass :: MISTOE => null()
    procedure(MORCON_IFACE), pointer, nopass :: MORCON => null()
    procedure(MORTS_IFACE), pointer, nopass :: MORTS => null()
    procedure(MSCHGET_IFACE), pointer, nopass :: MSCHGET => null()
    procedure(MSCHPUT_IFACE), pointer, nopass :: MSCHPUT => null()
    procedure(MSPPGT_IFACE), pointer, nopass :: MSPPGT => null()
    procedure(MSPPPT_IFACE), pointer, nopass :: MSPPPT => null()
    procedure(NATCRS_IFACE), pointer, nopass :: NATCRS => null()
    procedure(NATCRS_ARGS13_IFACE), pointer, nopass :: NATCRS_ARGS13 => null()
    procedure(NBOLT_IFACE), pointer, nopass :: NBOLT => null()
    procedure(NSPREC_IFACE), pointer, nopass :: NSPREC => null()
    procedure(OBFVOL_IFACE), pointer, nopass :: OBFVOL => null()
    procedure(OCFVOL_IFACE), pointer, nopass :: OCFVOL => null()
    procedure(ORGTAB_IFACE), pointer, nopass :: ORGTAB => null()
    procedure(ORGTRIP_IFACE), pointer, nopass :: ORGTRIP => null()
    procedure(ORIN_IFACE), pointer, nopass :: ORIN => null()
    procedure(PNFGS_IFACE), pointer, nopass :: PNFGS => null()
    procedure(PNWET_IFACE), pointer, nopass :: PNWET => null()
    procedure(PVREF1_ARGS3_IFACE), pointer, nopass :: PVREF1_ARGS3 => null()
    procedure(PVREF1_ARGS6_IFACE), pointer, nopass :: PVREF1_ARGS6 => null()
    procedure(PVREF4_ARGS3_IFACE), pointer, nopass :: PVREF4_ARGS3 => null()
    procedure(PVREF4_ARGS4_IFACE), pointer, nopass :: PVREF4_ARGS4 => null()
    procedure(R6CRWD_IFACE), pointer, nopass :: R6CRWD => null()
    procedure(RCON_IFACE), pointer, nopass :: RCON => null()
    procedure(RDATV_IFACE), pointer, nopass :: RDATV => null()
    procedure(RDCMPR_IFACE), pointer, nopass :: RDCMPR => null()
    procedure(RDDAM_IFACE), pointer, nopass :: RDDAM => null()
    procedure(RDESCP_IFACE), pointer, nopass :: RDESCP => null()
    procedure(RDESIN_IFACE), pointer, nopass :: RDESIN => null()
    procedure(RDESTB_IFACE), pointer, nopass :: RDESTB => null()
    procedure(RDIN_IFACE), pointer, nopass :: RDIN => null()
    procedure(RDINIT_IFACE), pointer, nopass :: RDINIT => null()
    procedure(RDKEY_IFACE), pointer, nopass :: RDKEY => null()
    procedure(RDMN1_IFACE), pointer, nopass :: RDMN1 => null()
    procedure(RDMN2_IFACE), pointer, nopass :: RDMN2 => null()
    procedure(RDPPGT_IFACE), pointer, nopass :: RDPPGT => null()
    procedure(RDPPPT_IFACE), pointer, nopass :: RDPPPT => null()
    procedure(RDPR_IFACE), pointer, nopass :: RDPR => null()
    procedure(RDPRIN_IFACE), pointer, nopass :: RDPRIN => null()
    procedure(RDSTR_IFACE), pointer, nopass :: RDSTR => null()
    procedure(RDTDEL_IFACE), pointer, nopass :: RDTDEL => null()
    procedure(RDTREG_IFACE), pointer, nopass :: RDTREG => null()
    procedure(RDTRES_IFACE), pointer, nopass :: RDTRES => null()
    procedure(RDTRIP_IFACE), pointer, nopass :: RDTRIP => null()
    procedure(RDTRP_IFACE), pointer, nopass :: RDTRP => null()
    procedure(SICHG_ARGS3_IFACE), pointer, nopass :: SICHG_ARGS3 => null()
    procedure(SICHG_ARGS4_IFACE), pointer, nopass :: SICHG_ARGS4 => null()
    procedure(SITSET_IFACE), pointer, nopass :: SITSET => null()
    procedure(SMDGF_IFACE), pointer, nopass :: SMDGF => null()
    procedure(SMHTGF_ARGS10_IFACE), pointer, nopass :: SMHTGF_ARGS10 => null()
    procedure(SMHTGF_ARGS11_IFACE), pointer, nopass :: SMHTGF_ARGS11 => null()
    procedure(SMHTGF_ARGS5_IFACE), pointer, nopass :: SMHTGF_ARGS5 => null()
    procedure(SMHTGF_ARGS7_IFACE), pointer, nopass :: SMHTGF_ARGS7 => null()
    procedure(SMHTGF_ARGS8_IFACE), pointer, nopass :: SMHTGF_ARGS8 => null()
    procedure(SMHTGF_ARGS8_EC_IFACE), pointer, nopass :: SMHTGF_ARGS8_EC => null()
    procedure(SMHTGF_ARGS9_IFACE), pointer, nopass :: SMHTGF_ARGS9 => null()
    procedure(SNGCOE_IFACE), pointer, nopass :: SNGCOE => null()
    procedure(SPCTRN_IFACE), pointer, nopass :: SPCTRN => null()
    procedure(SPRTHT_IFACE), pointer, nopass :: SPRTHT => null()
    procedure(SUMOUT_IFACE), pointer, nopass :: SUMOUT => null()
    procedure(VARMRT_ARGS3_IFACE), pointer, nopass :: VARMRT_ARGS3 => null()
    procedure(VARMRT_ARGS4_IFACE), pointer, nopass :: VARMRT_ARGS4 => null()
    procedure(VOLEQDEF_IFACE), pointer, nopass :: VOLEQDEF => null()
    procedure(VOLS_IFACE), pointer, nopass :: VOLS => null()
  end type VARIANT_DEFAULT

  interface
    subroutine BLKINIT_AK()
    end subroutine BLKINIT_AK
    subroutine BLKINIT_BC()
    end subroutine BLKINIT_BC
    subroutine BLKINIT_BM()
    end subroutine BLKINIT_BM
    subroutine BLKINIT_CA()
    end subroutine BLKINIT_CA
    subroutine BLKINIT_CI()
    end subroutine BLKINIT_CI
    subroutine BLKINIT_CR()
    end subroutine BLKINIT_CR
    subroutine BLKINIT_CS()
    end subroutine BLKINIT_CS
    subroutine BLKINIT_EC()
    end subroutine BLKINIT_EC
    subroutine BLKINIT_EM()
    end subroutine BLKINIT_EM
    subroutine BLKINIT_IE()
    end subroutine BLKINIT_IE
    subroutine BLKINIT_KT()
    end subroutine BLKINIT_KT
    subroutine BLKINIT_LS()
    end subroutine BLKINIT_LS
    subroutine BLKINIT_NC()
    end subroutine BLKINIT_NC
    subroutine BLKINIT_NE()
    end subroutine BLKINIT_NE
    subroutine BLKINIT_OC()
    end subroutine BLKINIT_OC
    subroutine BLKINIT_ON()
    end subroutine BLKINIT_ON
    subroutine BLKINIT_OP()
    end subroutine BLKINIT_OP
    subroutine BLKINIT_PN()
    end subroutine BLKINIT_PN
    subroutine BLKINIT_SN()
    end subroutine BLKINIT_SN
    subroutine BLKINIT_SO()
    end subroutine BLKINIT_SO
    subroutine BLKINIT_TT()
    end subroutine BLKINIT_TT
    subroutine BLKINIT_UT()
    end subroutine BLKINIT_UT
    subroutine BLKINIT_WC()
    end subroutine BLKINIT_WC
    subroutine BLKINIT_WS()
    end subroutine BLKINIT_WS
  end interface

contains

  subroutine INITIALIZE_VARIANT(CODE,FOUND)
    character(len=2), intent(in) :: CODE
    logical, intent(out) :: FOUND
    type(VARIANT_DEFAULT) :: DEFAULT

    call LOOKUP_VARIANT_DEFAULT(CODE,DEFAULT,FOUND)
    if (.not.FOUND) return

    call SET_VARIANT_CONFIG(CODE,DEFAULT%metric,DEFAULT%species,DEFAULT%trees,DEFAULT%plots, &
         &DEFAULT%sprouting,DEFAULT%forests)
    call BIND_DEFAULT(DEFAULT)
    call DEFAULT%initialize()
  end subroutine INITIALIZE_VARIANT

  logical function KNOWN_VARIANT(CODE)
    character(len=2), intent(in) :: CODE
    type(VARIANT_DEFAULT) :: DEFAULT
    logical :: FOUND

    ! Validate a donor against the same table without binding it or
    ! initializing any of its state in the selected variant's process.
    call LOOKUP_VARIANT_DEFAULT(CODE,DEFAULT,FOUND)
    KNOWN_VARIANT = FOUND
  end function KNOWN_VARIANT

  subroutine LOOKUP_VARIANT_DEFAULT(CODE,DEFAULT,FOUND)
    character(len=2), intent(in) :: CODE
    type(VARIANT_DEFAULT), intent(out) :: DEFAULT
    logical, intent(out) :: FOUND

    FOUND = .true.
    select case (CODE)
    case ('AK')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_AK, trees=3000, plots=500, &
           &sprouting=NSPSPE_AK, forests=MXFRCDS_AK, initialize=BLKINIT_AK, &
           &metric=.false., climate=.false., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.false., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VESTB, &
           &AUTSTK=AUTSTK_IE, &
           &BFVOL=BFVOL_FAMILY, &
           &BRATIO=BRATIO_AK, &
           &CCFCAL=CCFCAL_AK, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_STUB, &
           &CLAUESTB=CLAUESTB_STUB, &
           &CLGET=CLGET_STUB, &
           &CLGMULT=CLGMULT_STUB, &
           &CLIN=CLIN_STUB, &
           &CLINIT=CLINIT_STUB, &
           &CLKEY=CLKEY_STUB, &
           &CLMAXDEN=CLMAXDEN_STUB, &
           &CLMORTS=CLMORTS_STUB, &
           &CLPUT=CLPUT_STUB, &
           &CLSETACTV=CLSETACTV_STUB, &
           &CLSPVIAB=CLSPVIAB_STUB, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_AK, &
           &CROWN=CROWN_AK, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS6=DUBSCR_AK, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESADVH_ARGS7=ESADVH_AK, &
           &ESASID=ESASID_VESTB, &
           &ESDLAY=ESDLAY_AK, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNSPE_ARGS5_AK=ESNSPE_AK, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPADV_ARGS1=ESPADV_AK, &
           &ESPREP_ARGS3=ESPREP_AK, &
           &ESPSUB_ARGS1=ESPSUB_AK, &
           &ESPXCS_ARGS1=ESPXCS_AK, &
           &ESSPRT_ARGS5=ESSPRT_VESTB, &
           &ESSUBH_ARGS7=ESSUBH_AK, &
           &ESTAB=ESTAB_AK, &
           &ESTIME_ARGS0=ESTIME_AK, &
           &ESTOCK_ARGS6=ESTOCK_AK, &
           &ESTPP_ARGS5=ESTPP_AK, &
           &ESUCKR=ESUCKR_FAMILY, &
           &ESXCSH_ARGS5=ESXCSH_AK, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_AK, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_AK, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_AK, &
           &FORMCL=FORMCL_BASE, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_AK, &
           &HTCALC_ARGS8=HTCALC_AK, &
           &HTCONS=HTCONS_AK, &
           &HTDBH=HTDBH_PN, &
           &HTGF=HTGF_AK, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_FAMILY, &
           &MAICAL=MAICAL_AK, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_AK, &
           &MORTS=MORTS_AK, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VESTB, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &R6CRWD=R6CRWD_VSO, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_STUB, &
           &RDCMPR=RDCMPR_STUB, &
           &RDDAM=RDDAM_STUB, &
           &RDESCP=RDESCP_STUB, &
           &RDESIN=RDESIN_STUB, &
           &RDESTB=RDESTB_STUB, &
           &RDIN=RDIN_STUB, &
           &RDINIT=RDINIT_STUB, &
           &RDKEY=RDKEY_STUB, &
           &RDMN1=RDMN1_STUB, &
           &RDMN2=RDMN2_STUB, &
           &RDPPGT=RDPPGT_STUB, &
           &RDPPPT=RDPPPT_STUB, &
           &RDPR=RDPR_STUB, &
           &RDPRIN=RDPRIN_STUB, &
           &RDSTR=RDSTR_STUB, &
           &RDTDEL=RDTDEL_STUB, &
           &RDTREG=RDTREG_STUB, &
           &RDTRES=RDTRES_STUB, &
           &RDTRIP=RDTRIP_STUB, &
           &RDTRP=RDTRP_STUB, &
           &SITSET=SITSET_AK, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VESTB, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('BC')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_BC, trees=4000, plots=200, &
           &sprouting=NSPSPE_BC, forests=MXFRCDS_BC, initialize=BLKINIT_BC, &
           &metric=.true., climate=.true., cover=.false., economics=.false., &
           &fertilization=.false., mistletoe=.true., organon=.false., &
           &root_disease=.true., canadian_fire=.true., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_IE, &
           &BRATIO=BRATIO_VBASE, &
           &CCFCAL=CCFCAL_BC, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_BC, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_BC, &
           &CROWN=CROWN_BC, &
           &CVBROW=CVBROW_STUB, &
           &CVCNOP=CVCNOP_STUB, &
           &CVGET=CVGET_STUB, &
           &CVGO=CVGO_STUB, &
           &CVIN=CVIN_STUB, &
           &CVINIT=CVINIT_STUB, &
           &CVKEY=CVKEY_STUB, &
           &CVOUT=CVOUT_STUB, &
           &CVPUT=CVPUT_STUB, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_METRIC, &
           &DBSSUMRY_ARGS28=DBSSUMRY_METRIC, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS8_BC=DUBSCR_BC, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_STUB, &
           &ECHARV=ECHARV_STUB, &
           &ECIN=ECIN_STUB, &
           &ECINIT=ECINIT_STUB, &
           &ECKEY=ECKEY_STUB, &
           &ECNGET=ECNGET_STUB, &
           &ECNPUT=ECNPUT_STUB, &
           &ECSETP=ECSETP_STUB, &
           &ECSTATUS=ECSTATUS_STUB, &
           &ECVOL=ECVOL_STUB, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_FAMILY, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_STUB, &
           &FFIN=FFIN_STUB, &
           &FINDAG=FINDAG_IE, &
           &FMCANC=FMCANC_BC, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_BC, &
           &FMCFMD=FMCFMD_IE, &
           &FMCONS=FMCONS_BC, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BC, &
           &FMSVOL=FMSVOL_BC, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_BC, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_STUB, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN20=HABTYP_BC, &
           &HTCONS=HTCONS_BC, &
           &HTDBH=HTDBH_STUB, &
           &HTGF=HTGF_BC, &
           &INITRE=INITRE_FAMILY, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_BC, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_BC, &
           &MISPUTZ=MISPUTZ_BC, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NSPREC=NSPREC_VSTRP, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &R6CRWD=R6CRWD_BC, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_RD, &
           &RDCMPR=RDCMPR_RD, &
           &RDDAM=RDDAM_RD, &
           &RDESCP=RDESCP_RD, &
           &RDESIN=RDESIN_RD, &
           &RDESTB=RDESTB_RD, &
           &RDIN=RDIN_RD, &
           &RDINIT=RDINIT_RD, &
           &RDKEY=RDKEY_RD, &
           &RDMN1=RDMN1_RD, &
           &RDMN2=RDMN2_RD, &
           &RDPPGT=RDPPGT_RD, &
           &RDPPPT=RDPPPT_RD, &
           &RDPR=RDPR_RD, &
           &RDPRIN=RDPRIN_RD, &
           &RDSTR=RDSTR_RD, &
           &RDTDEL=RDTDEL_RD, &
           &RDTREG=RDTREG_RD, &
           &RDTRES=RDTRES_RD, &
           &RDTRIP=RDTRIP_RD, &
           &RDTRP=RDTRP_RD, &
           &SITSET=SITSET_BC, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_BC, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_BC, &
           &VOLS=VOLS_BC)
    case ('BM')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_BM, trees=3000, plots=500, &
           &sprouting=NSPSPE_BM, forests=MXFRCDS_BM, initialize=BLKINIT_BM, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.true., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_IE, &
           &BFVOL=BFVOL_FAMILY, &
           &BRATIO=BRATIO_BM, &
           &CCFCAL=CCFCAL_BM, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS6=DUBSCR_BM, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECOCLS=ECOCLS_FAMILY, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_FAMILY, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_BM, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_BM, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_FAMILY, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_FAMILY, &
           &HTCALC_ARGS6=HTCALC_BM, &
           &HTCONS=HTCONS_BM, &
           &HTDBH=HTDBH_BM, &
           &HTGF=HTGF_BM, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_EM, &
           &MAICAL=MAICAL_BM, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_RD, &
           &RDCMPR=RDCMPR_RD, &
           &RDDAM=RDDAM_RD, &
           &RDESCP=RDESCP_RD, &
           &RDESIN=RDESIN_RD, &
           &RDESTB=RDESTB_RD, &
           &RDIN=RDIN_RD, &
           &RDINIT=RDINIT_RD, &
           &RDKEY=RDKEY_RD, &
           &RDMN1=RDMN1_RD, &
           &RDMN2=RDMN2_RD, &
           &RDPPGT=RDPPGT_RD, &
           &RDPPPT=RDPPPT_RD, &
           &RDPR=RDPR_RD, &
           &RDPRIN=RDPRIN_RD, &
           &RDSTR=RDSTR_RD, &
           &RDTDEL=RDTDEL_RD, &
           &RDTREG=RDTREG_RD, &
           &RDTRES=RDTRES_RD, &
           &RDTRIP=RDTRIP_RD, &
           &RDTRP=RDTRP_RD, &
           &SICHG_ARGS3=SICHG_FAMILY, &
           &SITSET=SITSET_BM, &
           &SMHTGF_ARGS8=SMHTGF_BM, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('CA')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_CA, trees=3000, plots=500, &
           &sprouting=NSPSPE_CA, forests=MXFRCDS_CA, initialize=BLKINIT_CA, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.false., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_IE, &
           &BFVOL=BFVOL_FAMILY, &
           &BRATIO=BRATIO_CA, &
           &CCFCAL=CCFCAL_CA, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS8=DUBSCR_CA, &
           &DUNN=DUNN_VBASE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECOCLS=ECOCLS_FAMILY, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_CA, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_CA, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_CA, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_CA, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_FAMILY, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETDUNN=GETDUNN_VBASE, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_FAMILY, &
           &HTCALC_ARGS7=HTCALC_CA, &
           &HTCONS=HTCONS_CA, &
           &HTDBH=HTDBH_CA, &
           &HTGF=HTGF_CA, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_FAMILY, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &R6CRWD=R6CRWD_VSO, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_STUB, &
           &RDCMPR=RDCMPR_STUB, &
           &RDDAM=RDDAM_STUB, &
           &RDESCP=RDESCP_STUB, &
           &RDESIN=RDESIN_STUB, &
           &RDESTB=RDESTB_STUB, &
           &RDIN=RDIN_STUB, &
           &RDINIT=RDINIT_STUB, &
           &RDKEY=RDKEY_STUB, &
           &RDMN1=RDMN1_STUB, &
           &RDMN2=RDMN2_STUB, &
           &RDPPGT=RDPPGT_STUB, &
           &RDPPPT=RDPPPT_STUB, &
           &RDPR=RDPR_STUB, &
           &RDPRIN=RDPRIN_STUB, &
           &RDSTR=RDSTR_STUB, &
           &RDTDEL=RDTDEL_STUB, &
           &RDTREG=RDTREG_STUB, &
           &RDTRES=RDTRES_STUB, &
           &RDTRIP=RDTRIP_STUB, &
           &RDTRP=RDTRP_STUB, &
           &SICHG_ARGS3=SICHG_CA, &
           &SITSET=SITSET_CA, &
           &SMHTGF_ARGS11=SMHTGF_CA, &
           &SNGCOE=SNGCOE_CA, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VARMRT_ARGS3=VARMRT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('CI')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_CI, trees=3000, plots=500, &
           &sprouting=NSPSPE_CI, forests=MXFRCDS_CI, initialize=BLKINIT_CI, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.true., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VESTB, &
           &AUTSTK=AUTSTK_IE, &
           &BFVOL=BFVOL_VBASE, &
           &BRATIO=BRATIO_CI, &
           &CCFCAL=CCFCAL_CI, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_CI, &
           &CROWN=CROWN_CI, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS8=DUBSCR_CI, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESADVH_ARGS9=ESADVH_CI, &
           &ESASID=ESASID_VESTB, &
           &ESDLAY=ESDLAY_VBASE, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESFIXH=ESFIXH_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNSPE_ARGS5=ESNSPE_ESTB, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPADV_ARGS0=ESPADV_CI, &
           &ESPREP_ARGS4=ESPREP_ESTB, &
           &ESPSUB_ARGS0=ESPSUB_ESTB, &
           &ESPXCS_ARGS0=ESPXCS_ESTB, &
           &ESSPRT_ARGS5=ESSPRT_VESTB, &
           &ESSUBH_ARGS9=ESSUBH_CI, &
           &ESTAB=ESTAB_ESTB, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESTOCK_ARGS5=ESTOCK_ESTB, &
           &ESTPP_ARGS2=ESTPP_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &ESXCSH_ARGS6=ESXCSH_CI, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_CI, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_CI, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_BASE, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_CI, &
           &HTCONS=HTCONS_CI, &
           &HTDBH=HTDBH_STUB, &
           &HTGF=HTGF_CI, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_FAMILY, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VESTB, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &PVREF4_ARGS3=PVREF4_CI, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_RD, &
           &RDCMPR=RDCMPR_RD, &
           &RDDAM=RDDAM_RD, &
           &RDESCP=RDESCP_RD, &
           &RDESIN=RDESIN_RD, &
           &RDESTB=RDESTB_RD, &
           &RDIN=RDIN_RD, &
           &RDINIT=RDINIT_RD, &
           &RDKEY=RDKEY_RD, &
           &RDMN1=RDMN1_RD, &
           &RDMN2=RDMN2_RD, &
           &RDPPGT=RDPPGT_RD, &
           &RDPPPT=RDPPPT_RD, &
           &RDPR=RDPR_RD, &
           &RDPRIN=RDPRIN_RD, &
           &RDSTR=RDSTR_RD, &
           &RDTDEL=RDTDEL_RD, &
           &RDTREG=RDTREG_RD, &
           &RDTRES=RDTRES_RD, &
           &RDTRIP=RDTRIP_RD, &
           &RDTRP=RDTRP_RD, &
           &SITSET=SITSET_CI, &
           &SMHTGF_ARGS7=SMHTGF_CI, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VESTB, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('CR')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_CR, trees=3000, plots=500, &
           &sprouting=NSPSPE_CR, forests=MXFRCDS_CR, initialize=BLKINIT_CR, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.true., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_CR, &
           &BADIST=BADIST_CR, &
           &BFVOL=BFVOL_FAMILY, &
           &BRATIO=BRATIO_CR, &
           &CCFCAL=CCFCAL_CR, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_CR, &
           &CRCONS=CRCONS_CR, &
           &CROWN=CROWN_CR, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS6=DUBSCR_CR, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_FAMILY, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_CR, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_VUT, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_VUT, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FNDAG_ARGS7=FNDAG_CR, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_BASE, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_CR, &
           &HTCONS=HTCONS_CR, &
           &HTDBH=HTDBH_STUB, &
           &HTGF=HTGF_CR, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_FAMILY, &
           &MAICAL=MAICAL_CR, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_CR, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_RD, &
           &RDCMPR=RDCMPR_RD, &
           &RDDAM=RDDAM_RD, &
           &RDESCP=RDESCP_RD, &
           &RDESIN=RDESIN_RD, &
           &RDESTB=RDESTB_RD, &
           &RDIN=RDIN_RD, &
           &RDINIT=RDINIT_RD, &
           &RDKEY=RDKEY_RD, &
           &RDMN1=RDMN1_RD, &
           &RDMN2=RDMN2_RD, &
           &RDPPGT=RDPPGT_RD, &
           &RDPPPT=RDPPPT_RD, &
           &RDPR=RDPR_RD, &
           &RDPRIN=RDPRIN_RD, &
           &RDSTR=RDSTR_RD, &
           &RDTDEL=RDTDEL_RD, &
           &RDTREG=RDTREG_RD, &
           &RDTRES=RDTRES_RD, &
           &RDTRIP=RDTRIP_RD, &
           &RDTRP=RDTRP_RD, &
           &SITSET=SITSET_CR, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VARMRT_ARGS3=VARMRT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('CS')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_CS, trees=3000, plots=500, &
           &sprouting=NSPSPE_CS, forests=MXFRCDS_CS, initialize=BLKINIT_CS, &
           &metric=.false., climate=.false., cover=.false., economics=.true., &
           &fertilization=.true., mistletoe=.false., organon=.false., &
           &root_disease=.false., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_FAMILY, &
           &BALMOD_ARGS6=BALMOD_CS, &
           &BFVOL=BFVOL_LS, &
           &BRATIO=BRATIO_KT, &
           &CCFCAL=CCFCAL_LS, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_LS, &
           &CLACTV=CLACTV_STUB, &
           &CLAUESTB=CLAUESTB_STUB, &
           &CLGET=CLGET_STUB, &
           &CLGMULT=CLGMULT_STUB, &
           &CLIN=CLIN_STUB, &
           &CLINIT=CLINIT_STUB, &
           &CLKEY=CLKEY_STUB, &
           &CLMAXDEN=CLMAXDEN_STUB, &
           &CLMORTS=CLMORTS_STUB, &
           &CLPUT=CLPUT_STUB, &
           &CLSETACTV=CLSETACTV_STUB, &
           &CLSPVIAB=CLSPVIAB_STUB, &
           &CLSSTK=CLSSTK_FAMILY, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_STUB, &
           &CVCNOP=CVCNOP_STUB, &
           &CVGET=CVGET_STUB, &
           &CVGO=CVGO_STUB, &
           &CVIN=CVIN_STUB, &
           &CVINIT=CVINIT_STUB, &
           &CVKEY=CVKEY_STUB, &
           &CVOUT=CVOUT_STUB, &
           &CVPUT=CVPUT_STUB, &
           &CWCALC=CWCALC_LS, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS11=ESSUBH_SITE_FAMILY, &
           &ESTAB=ESTAB_LS, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_CS, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_CS, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_VBASE, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_BASE, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_AK, &
           &HTCALC_ARGS11=HTCALC_LS, &
           &HTCONS=HTCONS_LS, &
           &HTDBH=HTDBH_CS, &
           &HTGF=HTGF_LS, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS10=LOGS_NC, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_STUB, &
           &MISCNT=MISCNT_STUB, &
           &MISCPF=MISCPF_STUB, &
           &MISDAM=MISDAM_STUB, &
           &MISDGF=MISDGF_STUB, &
           &MISGET=MISGET_STUB, &
           &MISHGF=MISHGF_STUB, &
           &MISIN=MISIN_STUB, &
           &MISIN0=MISIN0_STUB, &
           &MISINF=MISINF_STUB, &
           &MISINT=MISINT_STUB, &
           &MISKEY=MISKEY_STUB, &
           &MISMRT=MISMRT_STUB, &
           &MISPRT=MISPRT_STUB, &
           &MISPUT=MISPUT_STUB, &
           &MISPUTZ=MISPUTZ_STUB, &
           &MISRAN=MISRAN_STUB, &
           &MISTOE=MISTOE_STUB, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_STUB, &
           &MSCHPUT=MSCHPUT_STUB, &
           &MSPPGT=MSPPGT_STUB, &
           &MSPPPT=MSPPPT_STUB, &
           &NATCRS=NATCRS_VVOLUME, &
           &NBOLT=NBOLT_FAMILY, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_STUB, &
           &RDCMPR=RDCMPR_STUB, &
           &RDDAM=RDDAM_STUB, &
           &RDESCP=RDESCP_STUB, &
           &RDESIN=RDESIN_STUB, &
           &RDESTB=RDESTB_STUB, &
           &RDIN=RDIN_STUB, &
           &RDINIT=RDINIT_STUB, &
           &RDKEY=RDKEY_STUB, &
           &RDMN1=RDMN1_STUB, &
           &RDMN2=RDMN2_STUB, &
           &RDPPGT=RDPPGT_STUB, &
           &RDPPPT=RDPPPT_STUB, &
           &RDPR=RDPR_STUB, &
           &RDPRIN=RDPRIN_STUB, &
           &RDSTR=RDSTR_STUB, &
           &RDTDEL=RDTDEL_STUB, &
           &RDTREG=RDTREG_STUB, &
           &RDTRES=RDTRES_STUB, &
           &RDTRIP=RDTRIP_STUB, &
           &RDTRP=RDTRP_STUB, &
           &SITSET=SITSET_CS, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VLS, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VARMRT_ARGS3=VARMRT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('EC')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_EC, trees=3000, plots=500, &
           &sprouting=NSPSPE_EC, forests=MXFRCDS_EC, initialize=BLKINIT_EC, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.true., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_IE, &
           &BFVOL=BFVOL_VBASE, &
           &BRATIO=BRATIO_EC, &
           &CCFCAL=CCFCAL_EC, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS6=DUBSCR_EC, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECOCLS=ECOCLS_FAMILY, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_FAMILY, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_EC, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_EC, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_FAMILY, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_FAMILY, &
           &HTCALC_ARGS6=HTCALC_EC, &
           &HTCONS=HTCONS_EC, &
           &HTDBH=HTDBH_EC, &
           &HTGF=HTGF_EC, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_EM, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &R6CRWD=R6CRWD_VSO, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_RD, &
           &RDCMPR=RDCMPR_RD, &
           &RDDAM=RDDAM_RD, &
           &RDESCP=RDESCP_RD, &
           &RDESIN=RDESIN_RD, &
           &RDESTB=RDESTB_RD, &
           &RDIN=RDIN_RD, &
           &RDINIT=RDINIT_RD, &
           &RDKEY=RDKEY_RD, &
           &RDMN1=RDMN1_RD, &
           &RDMN2=RDMN2_RD, &
           &RDPPGT=RDPPGT_RD, &
           &RDPPPT=RDPPPT_RD, &
           &RDPR=RDPR_RD, &
           &RDPRIN=RDPRIN_RD, &
           &RDSTR=RDSTR_RD, &
           &RDTDEL=RDTDEL_RD, &
           &RDTREG=RDTREG_RD, &
           &RDTRES=RDTRES_RD, &
           &RDTRIP=RDTRIP_RD, &
           &RDTRP=RDTRP_RD, &
           &SICHG_ARGS3=SICHG_FAMILY, &
           &SITSET=SITSET_EC, &
           &SMHTGF_ARGS8_EC=SMHTGF_EC, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VARMRT_ARGS3=VARMRT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('EM')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_EM, trees=3000, plots=500, &
           &sprouting=NSPSPE_EM, forests=MXFRCDS_EM, initialize=BLKINIT_EM, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.true., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VESTB, &
           &AUTSTK=AUTSTK_IE, &
           &BADIST=BADIST_CR, &
           &BFVOL=BFVOL_FAMILY, &
           &BRATIO=BRATIO_VBASE, &
           &CCFCAL=CCFCAL_EM, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS6=DUBSCR_EM, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESADVH_ARGS9=ESADVH_EM, &
           &ESASID=ESASID_VESTB, &
           &ESDLAY=ESDLAY_EM, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNSPE_ARGS5=ESNSPE_ESTB, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPADV_ARGS0=ESPADV_FAMILY, &
           &ESPREP_ARGS4=ESPREP_ESTB, &
           &ESPSUB_ARGS0=ESPSUB_EM, &
           &ESPXCS_ARGS0=ESPXCS_EM, &
           &ESSPRT_ARGS5=ESSPRT_VESTB, &
           &ESSUBH_ARGS9=ESSUBH_EM, &
           &ESTAB=ESTAB_ESTB, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESTOCK_ARGS5=ESTOCK_ESTB, &
           &ESTPP_ARGS2=ESTPP_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &ESXCSH_ARGS6=ESXCSH_EM, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_EM, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_EM, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_BASE, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_EM, &
           &HTCONS=HTCONS_EM, &
           &HTDBH=HTDBH_STUB, &
           &HTGF=HTGF_EM, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_EM, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VESTB, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &PVREF1_ARGS3=PVREF1_FAMILY, &
           &RCON=RCON_EM, &
           &RDATV=RDATV_RD, &
           &RDCMPR=RDCMPR_RD, &
           &RDDAM=RDDAM_RD, &
           &RDESCP=RDESCP_RD, &
           &RDESIN=RDESIN_RD, &
           &RDESTB=RDESTB_RD, &
           &RDIN=RDIN_RD, &
           &RDINIT=RDINIT_RD, &
           &RDKEY=RDKEY_RD, &
           &RDMN1=RDMN1_RD, &
           &RDMN2=RDMN2_RD, &
           &RDPPGT=RDPPGT_RD, &
           &RDPPPT=RDPPPT_RD, &
           &RDPR=RDPR_RD, &
           &RDPRIN=RDPRIN_RD, &
           &RDSTR=RDSTR_RD, &
           &RDTDEL=RDTDEL_RD, &
           &RDTREG=RDTREG_RD, &
           &RDTRES=RDTRES_RD, &
           &RDTRIP=RDTRIP_RD, &
           &RDTRP=RDTRP_RD, &
           &SITSET=SITSET_EM, &
           &SMDGF=SMDGF_EM, &
           &SMHTGF_ARGS5=SMHTGF_EM, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VESTB, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('IE')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_IE, trees=3000, plots=500, &
           &sprouting=NSPSPE_IE, forests=MXFRCDS_IE, initialize=BLKINIT_IE, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.true., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VESTB, &
           &AUTSTK=AUTSTK_IE, &
           &BADIST=BADIST_CR, &
           &BFVOL=BFVOL_FAMILY, &
           &BRATIO=BRATIO_VBASE, &
           &CCFCAL=CCFCAL_IE, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_IE, &
           &CROWN=CROWN_IE, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS8=DUBSCR_IE, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESADVH_ARGS9=ESADVH_IE, &
           &ESASID=ESASID_VESTB, &
           &ESDLAY=ESDLAY_VBASE, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESFIXH=ESFIXH_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNSPE_ARGS5=ESNSPE_ESTB, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPADV_ARGS0=ESPADV_FAMILY, &
           &ESPREP_ARGS4=ESPREP_ESTB, &
           &ESPSUB_ARGS0=ESPSUB_ESTB, &
           &ESPXCS_ARGS0=ESPXCS_ESTB, &
           &ESSPRT_ARGS5=ESSPRT_VESTB, &
           &ESSUBH_ARGS9=ESSUBH_FAMILY, &
           &ESTAB=ESTAB_ESTB, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESTOCK_ARGS5=ESTOCK_ESTB, &
           &ESTPP_ARGS2=ESTPP_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &ESXCSH_ARGS6=ESXCSH_IE, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_IE, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_IE, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_FAMILY, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_IE, &
           &HTCONS=HTCONS_IE, &
           &HTDBH=HTDBH_STUB, &
           &HTGF=HTGF_IE, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_FAMILY, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VESTB, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &PVREF1_ARGS6=PVREF1_IE, &
           &R6CRWD=R6CRWD_VSO, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_RD, &
           &RDCMPR=RDCMPR_RD, &
           &RDDAM=RDDAM_RD, &
           &RDESCP=RDESCP_RD, &
           &RDESIN=RDESIN_RD, &
           &RDESTB=RDESTB_RD, &
           &RDIN=RDIN_RD, &
           &RDINIT=RDINIT_RD, &
           &RDKEY=RDKEY_RD, &
           &RDMN1=RDMN1_RD, &
           &RDMN2=RDMN2_RD, &
           &RDPPGT=RDPPGT_RD, &
           &RDPPPT=RDPPPT_RD, &
           &RDPR=RDPR_RD, &
           &RDPRIN=RDPRIN_RD, &
           &RDSTR=RDSTR_RD, &
           &RDTDEL=RDTDEL_RD, &
           &RDTREG=RDTREG_RD, &
           &RDTRES=RDTRES_RD, &
           &RDTRIP=RDTRIP_RD, &
           &RDTRP=RDTRP_RD, &
           &SITSET=SITSET_IE, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VESTB, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('KT')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_KT, trees=3000, plots=500, &
           &sprouting=NSPSPE_KT, forests=MXFRCDS_KT, initialize=BLKINIT_KT, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.true., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VESTB, &
           &AUTSTK=AUTSTK_IE, &
           &BFVOL=BFVOL_VBASE, &
           &BRATIO=BRATIO_KT, &
           &CCFCAL=CCFCAL_KT, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS5=DUBSCR_KT, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESADVH_ARGS9=ESADVH_KT, &
           &ESASID=ESASID_VESTB, &
           &ESDLAY=ESDLAY_VBASE, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNSPE_ARGS5=ESNSPE_ESTB, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPADV_ARGS0=ESPADV_FAMILY, &
           &ESPREP_ARGS4=ESPREP_ESTB, &
           &ESPSUB_ARGS0=ESPSUB_ESTB, &
           &ESPXCS_ARGS0=ESPXCS_ESTB, &
           &ESSPRT_ARGS5=ESSPRT_VESTB, &
           &ESSUBH_ARGS9=ESSUBH_FAMILY, &
           &ESTAB=ESTAB_ESTB, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESTOCK_ARGS5=ESTOCK_ESTB, &
           &ESTPP_ARGS2=ESTPP_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &ESXCSH_ARGS6=ESXCSH_KT, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_KT, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_IE, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_BASE, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_KT, &
           &FORMCL=FORMCL_BASE, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_KT, &
           &HTCONS=HTCONS_KT, &
           &HTGF=HTGF_KT, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_FAMILY, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VESTB, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &PVREF1_ARGS3=PVREF1_FAMILY, &
           &R6CRWD=R6CRWD_VSO, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_RD, &
           &RDCMPR=RDCMPR_RD, &
           &RDDAM=RDDAM_RD, &
           &RDESCP=RDESCP_RD, &
           &RDESIN=RDESIN_RD, &
           &RDESTB=RDESTB_RD, &
           &RDIN=RDIN_RD, &
           &RDINIT=RDINIT_RD, &
           &RDKEY=RDKEY_RD, &
           &RDMN1=RDMN1_RD, &
           &RDMN2=RDMN2_RD, &
           &RDPPGT=RDPPGT_RD, &
           &RDPPPT=RDPPPT_RD, &
           &RDPR=RDPR_RD, &
           &RDPRIN=RDPRIN_RD, &
           &RDSTR=RDSTR_RD, &
           &RDTDEL=RDTDEL_RD, &
           &RDTREG=RDTREG_RD, &
           &RDTRES=RDTRES_RD, &
           &RDTRIP=RDTRIP_RD, &
           &RDTRP=RDTRP_RD, &
           &SITSET=SITSET_KT, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VESTB, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('LS')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_LS, trees=3000, plots=500, &
           &sprouting=NSPSPE_LS, forests=MXFRCDS_LS, initialize=BLKINIT_LS, &
           &metric=.false., climate=.false., cover=.false., economics=.true., &
           &fertilization=.true., mistletoe=.false., organon=.false., &
           &root_disease=.false., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_FAMILY, &
           &BALMOD_ARGS6=BALMOD_LS, &
           &BFVOL=BFVOL_LS, &
           &BRATIO=BRATIO_LS, &
           &CCFCAL=CCFCAL_LS, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_LS, &
           &CLACTV=CLACTV_STUB, &
           &CLAUESTB=CLAUESTB_STUB, &
           &CLGET=CLGET_STUB, &
           &CLGMULT=CLGMULT_STUB, &
           &CLIN=CLIN_STUB, &
           &CLINIT=CLINIT_STUB, &
           &CLKEY=CLKEY_STUB, &
           &CLMAXDEN=CLMAXDEN_STUB, &
           &CLMORTS=CLMORTS_STUB, &
           &CLPUT=CLPUT_STUB, &
           &CLSETACTV=CLSETACTV_STUB, &
           &CLSPVIAB=CLSPVIAB_STUB, &
           &CLSSTK=CLSSTK_FAMILY, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_STUB, &
           &CVCNOP=CVCNOP_STUB, &
           &CVGET=CVGET_STUB, &
           &CVGO=CVGO_STUB, &
           &CVIN=CVIN_STUB, &
           &CVINIT=CVINIT_STUB, &
           &CVKEY=CVKEY_STUB, &
           &CVOUT=CVOUT_STUB, &
           &CVPUT=CVPUT_STUB, &
           &CWCALC=CWCALC_LS, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS11=ESSUBH_SITE_FAMILY, &
           &ESTAB=ESTAB_LS, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_CS, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_LS, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_VBASE, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_BASE, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_FAMILY, &
           &HTCALC_ARGS11=HTCALC_LS, &
           &HTCONS=HTCONS_LS, &
           &HTDBH=HTDBH_LS, &
           &HTGF=HTGF_LS, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS10=LOGS_NC, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_STUB, &
           &MISCNT=MISCNT_STUB, &
           &MISCPF=MISCPF_STUB, &
           &MISDAM=MISDAM_STUB, &
           &MISDGF=MISDGF_STUB, &
           &MISGET=MISGET_STUB, &
           &MISHGF=MISHGF_STUB, &
           &MISIN=MISIN_STUB, &
           &MISIN0=MISIN0_STUB, &
           &MISINF=MISINF_STUB, &
           &MISINT=MISINT_STUB, &
           &MISKEY=MISKEY_STUB, &
           &MISMRT=MISMRT_STUB, &
           &MISPRT=MISPRT_STUB, &
           &MISPUT=MISPUT_STUB, &
           &MISPUTZ=MISPUTZ_STUB, &
           &MISRAN=MISRAN_STUB, &
           &MISTOE=MISTOE_STUB, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_STUB, &
           &MSCHPUT=MSCHPUT_STUB, &
           &MSPPGT=MSPPGT_STUB, &
           &MSPPPT=MSPPPT_STUB, &
           &NATCRS=NATCRS_VVOLUME, &
           &NBOLT=NBOLT_FAMILY, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_STUB, &
           &RDCMPR=RDCMPR_STUB, &
           &RDDAM=RDDAM_STUB, &
           &RDESCP=RDESCP_STUB, &
           &RDESIN=RDESIN_STUB, &
           &RDESTB=RDESTB_STUB, &
           &RDIN=RDIN_STUB, &
           &RDINIT=RDINIT_STUB, &
           &RDKEY=RDKEY_STUB, &
           &RDMN1=RDMN1_STUB, &
           &RDMN2=RDMN2_STUB, &
           &RDPPGT=RDPPGT_STUB, &
           &RDPPPT=RDPPPT_STUB, &
           &RDPR=RDPR_STUB, &
           &RDPRIN=RDPRIN_STUB, &
           &RDSTR=RDSTR_STUB, &
           &RDTDEL=RDTDEL_STUB, &
           &RDTREG=RDTREG_STUB, &
           &RDTRES=RDTRES_STUB, &
           &RDTRIP=RDTRIP_STUB, &
           &RDTRP=RDTRP_STUB, &
           &SITSET=SITSET_LS, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VLS, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VARMRT_ARGS3=VARMRT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('NC')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_NC, trees=3000, plots=500, &
           &sprouting=NSPSPE_NC, forests=MXFRCDS_NC, initialize=BLKINIT_NC, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.true., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_IE, &
           &BFVOL=BFVOL_FAMILY, &
           &BRATIO=BRATIO_NC, &
           &CCFCAL=CCFCAL_NC, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS8=DUBSCR_NC, &
           &DUNN=DUNN_VBASE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECOCLS=ECOCLS_FAMILY, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_FAMILY, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_NC, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_NC, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_BASE, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_FAMILY, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETDUNN=GETDUNN_VBASE, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_FAMILY, &
           &HTCALC_ARGS6=HTCALC_NC, &
           &HTCONS=HTCONS_NC, &
           &HTDBH=HTDBH_NC, &
           &HTGF=HTGF_NC, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS10=LOGS_NC, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &R6CRWD=R6CRWD_VSO, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_RD, &
           &RDCMPR=RDCMPR_RD, &
           &RDDAM=RDDAM_RD, &
           &RDESCP=RDESCP_RD, &
           &RDESIN=RDESIN_RD, &
           &RDESTB=RDESTB_RD, &
           &RDIN=RDIN_RD, &
           &RDINIT=RDINIT_RD, &
           &RDKEY=RDKEY_RD, &
           &RDMN1=RDMN1_RD, &
           &RDMN2=RDMN2_RD, &
           &RDPPGT=RDPPGT_RD, &
           &RDPPPT=RDPPPT_RD, &
           &RDPR=RDPR_RD, &
           &RDPRIN=RDPRIN_RD, &
           &RDSTR=RDSTR_RD, &
           &RDTDEL=RDTDEL_RD, &
           &RDTREG=RDTREG_RD, &
           &RDTRES=RDTRES_RD, &
           &RDTRIP=RDTRIP_RD, &
           &RDTRP=RDTRP_RD, &
           &SICHG_ARGS4=SICHG_NC, &
           &SITSET=SITSET_NC, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('NE')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_NE, trees=3000, plots=500, &
           &sprouting=NSPSPE_NE, forests=MXFRCDS_NE, initialize=BLKINIT_NE, &
           &metric=.false., climate=.false., cover=.false., economics=.true., &
           &fertilization=.true., mistletoe=.false., organon=.false., &
           &root_disease=.false., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_NE, &
           &BADIST=BADIST_NE, &
           &BALMOD_ARGS3=BALMOD_NE, &
           &BFVOL=BFVOL_LS, &
           &BRATIO=BRATIO_KT, &
           &CCFCAL=CCFCAL_LS, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_LS, &
           &CLACTV=CLACTV_STUB, &
           &CLAUESTB=CLAUESTB_STUB, &
           &CLGET=CLGET_STUB, &
           &CLGMULT=CLGMULT_STUB, &
           &CLIN=CLIN_STUB, &
           &CLINIT=CLINIT_STUB, &
           &CLKEY=CLKEY_STUB, &
           &CLMAXDEN=CLMAXDEN_STUB, &
           &CLMORTS=CLMORTS_STUB, &
           &CLPUT=CLPUT_STUB, &
           &CLSETACTV=CLSETACTV_STUB, &
           &CLSPVIAB=CLSPVIAB_STUB, &
           &CLSSTK=CLSSTK_NE, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_STUB, &
           &CVCNOP=CVCNOP_STUB, &
           &CVGET=CVGET_STUB, &
           &CVGO=CVGO_STUB, &
           &CVIN=CVIN_STUB, &
           &CVINIT=CVINIT_STUB, &
           &CVKEY=CVKEY_STUB, &
           &CVOUT=CVOUT_STUB, &
           &CVPUT=CVPUT_STUB, &
           &CWCALC=CWCALC_LS, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS11=ESSUBH_SITE_FAMILY, &
           &ESTAB=ESTAB_LS, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_NE, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_AK, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_VBASE, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_BASE, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_AK, &
           &HTCALC_ARGS11=HTCALC_LS, &
           &HTCONS=HTCONS_LS, &
           &HTDBH=HTDBH_NE, &
           &HTGF=HTGF_LS, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_FAMILY, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_STUB, &
           &MISCNT=MISCNT_STUB, &
           &MISCPF=MISCPF_STUB, &
           &MISDAM=MISDAM_STUB, &
           &MISDGF=MISDGF_STUB, &
           &MISGET=MISGET_STUB, &
           &MISHGF=MISHGF_STUB, &
           &MISIN=MISIN_STUB, &
           &MISIN0=MISIN0_STUB, &
           &MISINF=MISINF_STUB, &
           &MISINT=MISINT_STUB, &
           &MISKEY=MISKEY_STUB, &
           &MISMRT=MISMRT_STUB, &
           &MISPRT=MISPRT_STUB, &
           &MISPUT=MISPUT_STUB, &
           &MISPUTZ=MISPUTZ_STUB, &
           &MISRAN=MISRAN_STUB, &
           &MISTOE=MISTOE_STUB, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_STUB, &
           &MSCHPUT=MSCHPUT_STUB, &
           &MSPPGT=MSPPGT_STUB, &
           &MSPPPT=MSPPPT_STUB, &
           &NATCRS=NATCRS_VVOLUME, &
           &NBOLT=NBOLT_FAMILY, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_STUB, &
           &RDCMPR=RDCMPR_STUB, &
           &RDDAM=RDDAM_STUB, &
           &RDESCP=RDESCP_STUB, &
           &RDESIN=RDESIN_STUB, &
           &RDESTB=RDESTB_STUB, &
           &RDIN=RDIN_STUB, &
           &RDINIT=RDINIT_STUB, &
           &RDKEY=RDKEY_STUB, &
           &RDMN1=RDMN1_STUB, &
           &RDMN2=RDMN2_STUB, &
           &RDPPGT=RDPPGT_STUB, &
           &RDPPPT=RDPPPT_STUB, &
           &RDPR=RDPR_STUB, &
           &RDPRIN=RDPRIN_STUB, &
           &RDSTR=RDSTR_STUB, &
           &RDTDEL=RDTDEL_STUB, &
           &RDTREG=RDTREG_STUB, &
           &RDTRES=RDTRES_STUB, &
           &RDTRIP=RDTRIP_STUB, &
           &RDTRP=RDTRP_STUB, &
           &SITSET=SITSET_NE, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VLS, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VARMRT_ARGS3=VARMRT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('OC')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_OC, trees=3000, plots=500, &
           &sprouting=NSPSPE_OC, forests=MXFRCDS_OC, initialize=BLKINIT_OC, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.true., &
           &root_disease=.false., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_IE, &
           &BFVOL=BFVOL_FAMILY, &
           &BRATIO=BRATIO_CA, &
           &CCFCAL=CCFCAL_CA, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS8=DUBSCR_CA, &
           &DUNN=DUNN_VBASE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECOCLS=ECOCLS_FAMILY, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_CA, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_CA, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_CA, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_CA, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_FAMILY, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETDUNN=GETDUNN_VBASE, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_ORGANON, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_FAMILY, &
           &HTCALC_ARGS7=HTCALC_CA, &
           &HTCONS=HTCONS_OC, &
           &HTDBH=HTDBH_CA, &
           &HTGF=HTGF_OC, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_FAMILY, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_VORGANON, &
           &ORGTRIP=ORGTRIP_ORGANON, &
           &ORIN=ORIN_VORGANON, &
           &R6CRWD=R6CRWD_VSO, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_STUB, &
           &RDCMPR=RDCMPR_STUB, &
           &RDDAM=RDDAM_STUB, &
           &RDESCP=RDESCP_STUB, &
           &RDESIN=RDESIN_STUB, &
           &RDESTB=RDESTB_STUB, &
           &RDIN=RDIN_STUB, &
           &RDINIT=RDINIT_STUB, &
           &RDKEY=RDKEY_STUB, &
           &RDMN1=RDMN1_STUB, &
           &RDMN2=RDMN2_STUB, &
           &RDPPGT=RDPPGT_STUB, &
           &RDPPPT=RDPPPT_STUB, &
           &RDPR=RDPR_STUB, &
           &RDPRIN=RDPRIN_STUB, &
           &RDSTR=RDSTR_STUB, &
           &RDTDEL=RDTDEL_STUB, &
           &RDTREG=RDTREG_STUB, &
           &RDTRES=RDTRES_STUB, &
           &RDTRIP=RDTRIP_STUB, &
           &RDTRP=RDTRP_STUB, &
           &SICHG_ARGS3=SICHG_CA, &
           &SITSET=SITSET_OC, &
           &SMHTGF_ARGS11=SMHTGF_CA, &
           &SNGCOE=SNGCOE_CA, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VARMRT_ARGS3=VARMRT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('ON')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_ON, trees=6000, plots=200, &
           &sprouting=NSPSPE_ON, forests=MXFRCDS_ON, initialize=BLKINIT_ON, &
           &metric=.true., climate=.false., cover=.false., economics=.false., &
           &fertilization=.false., mistletoe=.false., organon=.false., &
           &root_disease=.false., canadian_fire=.true., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_FAMILY, &
           &BALMOD_ARGS6=BALMOD_ON, &
           &BFVOL=BFVOL_LS, &
           &BRATIO=BRATIO_ON, &
           &CCFCAL=CCFCAL_LS, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_LS, &
           &CLACTV=CLACTV_STUB, &
           &CLAUESTB=CLAUESTB_STUB, &
           &CLGET=CLGET_STUB, &
           &CLGMULT=CLGMULT_STUB, &
           &CLIN=CLIN_STUB, &
           &CLINIT=CLINIT_STUB, &
           &CLKEY=CLKEY_STUB, &
           &CLMAXDEN=CLMAXDEN_STUB, &
           &CLMORTS=CLMORTS_STUB, &
           &CLPUT=CLPUT_STUB, &
           &CLSETACTV=CLSETACTV_STUB, &
           &CLSPVIAB=CLSPVIAB_STUB, &
           &CLSSTK=CLSSTK_FAMILY, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_STUB, &
           &CVCNOP=CVCNOP_STUB, &
           &CVGET=CVGET_STUB, &
           &CVGO=CVGO_STUB, &
           &CVIN=CVIN_STUB, &
           &CVINIT=CVINIT_STUB, &
           &CVKEY=CVKEY_STUB, &
           &CVOUT=CVOUT_STUB, &
           &CVPUT=CVPUT_STUB, &
           &CWCALC=CWCALC_LS, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_METRIC, &
           &DBSSUMRY_ARGS28=DBSSUMRY_METRIC, &
           &DGBND=DGBND_ON, &
           &DISPLY=DISPLY_FAMILY, &
           &DUNN=DUNN_ON, &
           &ECCALC=ECCALC_STUB, &
           &ECHARV=ECHARV_STUB, &
           &ECIN=ECIN_STUB, &
           &ECINIT=ECINIT_STUB, &
           &ECKEY=ECKEY_STUB, &
           &ECNGET=ECNGET_STUB, &
           &ECNPUT=ECNPUT_STUB, &
           &ECSETP=ECSETP_STUB, &
           &ECSTATUS=ECSTATUS_STUB, &
           &ECVOL=ECVOL_STUB, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_FAMILY, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_STUB, &
           &FFIN=FFIN_STUB, &
           &FINDAG=FINDAG_ON, &
           &FMCANC=FMCANC_BC, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_BC, &
           &FMCFMD=FMCFMD_LS, &
           &FMCONS=FMCONS_BC, &
           &FMCROW=FMCROW_VBASE, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_BASE, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_STUB, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_AK, &
           &HTCALC_ARGS14=HTCALC_ON, &
           &HTCONS=HTCONS_ON, &
           &HTDBH=HTDBH_LS, &
           &HTGF=HTGF_ON, &
           &INITRE=INITRE_FAMILY, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_STUB, &
           &MISCNT=MISCNT_STUB, &
           &MISCPF=MISCPF_STUB, &
           &MISDAM=MISDAM_STUB, &
           &MISDGF=MISDGF_STUB, &
           &MISGET=MISGET_STUB, &
           &MISHGF=MISHGF_STUB, &
           &MISIN=MISIN_STUB, &
           &MISIN0=MISIN0_STUB, &
           &MISINF=MISINF_STUB, &
           &MISINT=MISINT_STUB, &
           &MISKEY=MISKEY_STUB, &
           &MISMRT=MISMRT_STUB, &
           &MISPRT=MISPRT_STUB, &
           &MISPUT=MISPUT_STUB, &
           &MISPUTZ=MISPUTZ_STUB, &
           &MISRAN=MISRAN_STUB, &
           &MISTOE=MISTOE_STUB, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_STUB, &
           &MSCHPUT=MSCHPUT_STUB, &
           &MSPPGT=MSPPGT_STUB, &
           &MSPPPT=MSPPPT_STUB, &
           &NATCRS_ARGS13=NATCRS_ON, &
           &NBOLT=NBOLT_FAMILY, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_ON, &
           &OCFVOL=OCFVOL_ON, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_STUB, &
           &RDCMPR=RDCMPR_STUB, &
           &RDDAM=RDDAM_STUB, &
           &RDESCP=RDESCP_STUB, &
           &RDESIN=RDESIN_STUB, &
           &RDESTB=RDESTB_STUB, &
           &RDIN=RDIN_STUB, &
           &RDINIT=RDINIT_STUB, &
           &RDKEY=RDKEY_STUB, &
           &RDMN1=RDMN1_STUB, &
           &RDMN2=RDMN2_STUB, &
           &RDPPGT=RDPPGT_STUB, &
           &RDPPPT=RDPPPT_STUB, &
           &RDPR=RDPR_STUB, &
           &RDPRIN=RDPRIN_STUB, &
           &RDSTR=RDSTR_STUB, &
           &RDTDEL=RDTDEL_STUB, &
           &RDTREG=RDTREG_STUB, &
           &RDTRES=RDTRES_STUB, &
           &RDTRIP=RDTRIP_STUB, &
           &RDTRP=RDTRP_STUB, &
           &SITSET=SITSET_ON, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_ON, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VARMRT_ARGS4=VARMRT_ON, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_ON)
    case ('OP')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_OP, trees=3000, plots=500, &
           &sprouting=NSPSPE_OP, forests=MXFRCDS_OP, initialize=BLKINIT_OP, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.true., &
           &root_disease=.false., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_IE, &
           &BFVOL=BFVOL_FAMILY, &
           &BRATIO=BRATIO_PN, &
           &CCFCAL=CCFCAL_PN, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_WC, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS8=DUBSCR_WC, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECOCLS=ECOCLS_FAMILY, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_WC, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_WC, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_BASE, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_FAMILY, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_ORGANON, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_FAMILY, &
           &HTCALC_ARGS6=HTCALC_PN, &
           &HTCONS=HTCONS_OP, &
           &HTDBH=HTDBH_PN, &
           &HTGF=HTGF_OP, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_FAMILY, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_VORGANON, &
           &ORGTRIP=ORGTRIP_ORGANON, &
           &ORIN=ORIN_VORGANON, &
           &PNFGS=PNFGS_FAMILY, &
           &PNWET=PNWET_FAMILY, &
           &R6CRWD=R6CRWD_VSO, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_STUB, &
           &RDCMPR=RDCMPR_STUB, &
           &RDDAM=RDDAM_STUB, &
           &RDESCP=RDESCP_STUB, &
           &RDESIN=RDESIN_STUB, &
           &RDESTB=RDESTB_STUB, &
           &RDIN=RDIN_STUB, &
           &RDINIT=RDINIT_STUB, &
           &RDKEY=RDKEY_STUB, &
           &RDMN1=RDMN1_STUB, &
           &RDMN2=RDMN2_STUB, &
           &RDPPGT=RDPPGT_STUB, &
           &RDPPPT=RDPPPT_STUB, &
           &RDPR=RDPR_STUB, &
           &RDPRIN=RDPRIN_STUB, &
           &RDSTR=RDSTR_STUB, &
           &RDTDEL=RDTDEL_STUB, &
           &RDTREG=RDTREG_STUB, &
           &RDTRES=RDTRES_STUB, &
           &RDTRIP=RDTRIP_STUB, &
           &RDTRP=RDTRP_STUB, &
           &SICHG_ARGS3=SICHG_FAMILY, &
           &SITSET=SITSET_OP, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('PN')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_PN, trees=3000, plots=500, &
           &sprouting=NSPSPE_PN, forests=MXFRCDS_PN, initialize=BLKINIT_PN, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.true., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_IE, &
           &BFVOL=BFVOL_FAMILY, &
           &BRATIO=BRATIO_PN, &
           &CCFCAL=CCFCAL_PN, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_WC, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS8=DUBSCR_WC, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECOCLS=ECOCLS_FAMILY, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_WC, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_WC, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_BASE, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_FAMILY, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_FAMILY, &
           &HTCALC_ARGS6=HTCALC_PN, &
           &HTCONS=HTCONS_WC, &
           &HTDBH=HTDBH_PN, &
           &HTGF=HTGF_WC, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_FAMILY, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &PNFGS=PNFGS_FAMILY, &
           &PNWET=PNWET_FAMILY, &
           &R6CRWD=R6CRWD_VSO, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_RD, &
           &RDCMPR=RDCMPR_RD, &
           &RDDAM=RDDAM_RD, &
           &RDESCP=RDESCP_RD, &
           &RDESIN=RDESIN_RD, &
           &RDESTB=RDESTB_RD, &
           &RDIN=RDIN_RD, &
           &RDINIT=RDINIT_RD, &
           &RDKEY=RDKEY_RD, &
           &RDMN1=RDMN1_RD, &
           &RDMN2=RDMN2_RD, &
           &RDPPGT=RDPPGT_RD, &
           &RDPPPT=RDPPPT_RD, &
           &RDPR=RDPR_RD, &
           &RDPRIN=RDPRIN_RD, &
           &RDSTR=RDSTR_RD, &
           &RDTDEL=RDTDEL_RD, &
           &RDTREG=RDTREG_RD, &
           &RDTRES=RDTRES_RD, &
           &RDTRIP=RDTRIP_RD, &
           &RDTRP=RDTRP_RD, &
           &SICHG_ARGS3=SICHG_FAMILY, &
           &SITSET=SITSET_PN, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('SN')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_SN, trees=3000, plots=500, &
           &sprouting=NSPSPE_SN, forests=MXFRCDS_SN, initialize=BLKINIT_SN, &
           &metric=.false., climate=.false., cover=.false., economics=.true., &
           &fertilization=.true., mistletoe=.false., organon=.false., &
           &root_disease=.false., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_IE, &
           &BFVOL=BFVOL_LS, &
           &BRATIO=BRATIO_SN, &
           &CCFCAL=CCFCAL_LS, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_LS, &
           &CLACTV=CLACTV_STUB, &
           &CLAUESTB=CLAUESTB_STUB, &
           &CLGET=CLGET_STUB, &
           &CLGMULT=CLGMULT_STUB, &
           &CLIN=CLIN_STUB, &
           &CLINIT=CLINIT_STUB, &
           &CLKEY=CLKEY_STUB, &
           &CLMAXDEN=CLMAXDEN_STUB, &
           &CLMORTS=CLMORTS_STUB, &
           &CLPUT=CLPUT_STUB, &
           &CLSETACTV=CLSETACTV_STUB, &
           &CLSPVIAB=CLSPVIAB_STUB, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_STUB, &
           &CVCNOP=CVCNOP_STUB, &
           &CVGET=CVGET_STUB, &
           &CVGO=CVGO_STUB, &
           &CVIN=CVIN_STUB, &
           &CVINIT=CVINIT_STUB, &
           &CVKEY=CVKEY_STUB, &
           &CVOUT=CVOUT_STUB, &
           &CVPUT=CVPUT_STUB, &
           &CWCALC=CWCALC_LS, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_SN, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS2=DUBSCR_SN, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_SN, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_SN, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_SN, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_CS, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_SN, &
           &FORMCL=FORMCL_BASE, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_SN, &
           &HTCALC_ARGS8=HTCALC_SN, &
           &HTCONS=HTCONS_SN, &
           &HTDBH=HTDBH_SN, &
           &HTGF=HTGF_SN, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS10=LOGS_NC, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_STUB, &
           &MISCNT=MISCNT_STUB, &
           &MISCPF=MISCPF_STUB, &
           &MISDAM=MISDAM_STUB, &
           &MISDGF=MISDGF_STUB, &
           &MISGET=MISGET_STUB, &
           &MISHGF=MISHGF_STUB, &
           &MISIN=MISIN_STUB, &
           &MISIN0=MISIN0_STUB, &
           &MISINF=MISINF_STUB, &
           &MISINT=MISINT_STUB, &
           &MISKEY=MISKEY_STUB, &
           &MISMRT=MISMRT_STUB, &
           &MISPRT=MISPRT_STUB, &
           &MISPUT=MISPUT_STUB, &
           &MISPUTZ=MISPUTZ_STUB, &
           &MISRAN=MISRAN_STUB, &
           &MISTOE=MISTOE_STUB, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_STUB, &
           &MSCHPUT=MSCHPUT_STUB, &
           &MSPPGT=MSPPGT_STUB, &
           &MSPPPT=MSPPPT_STUB, &
           &NATCRS=NATCRS_VVOLUME, &
           &NBOLT=NBOLT_FAMILY, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_STUB, &
           &RDCMPR=RDCMPR_STUB, &
           &RDDAM=RDDAM_STUB, &
           &RDESCP=RDESCP_STUB, &
           &RDESIN=RDESIN_STUB, &
           &RDESTB=RDESTB_STUB, &
           &RDIN=RDIN_STUB, &
           &RDINIT=RDINIT_STUB, &
           &RDKEY=RDKEY_STUB, &
           &RDMN1=RDMN1_STUB, &
           &RDMN2=RDMN2_STUB, &
           &RDPPGT=RDPPGT_STUB, &
           &RDPPPT=RDPPPT_STUB, &
           &RDPR=RDPR_STUB, &
           &RDPRIN=RDPRIN_STUB, &
           &RDSTR=RDSTR_STUB, &
           &RDTDEL=RDTDEL_STUB, &
           &RDTREG=RDTREG_STUB, &
           &RDTRES=RDTRES_STUB, &
           &RDTRIP=RDTRIP_STUB, &
           &RDTRP=RDTRP_STUB, &
           &SITSET=SITSET_SN, &
           &SNGCOE=SNGCOE_SN, &
           &SPCTRN=SPCTRN_VLS, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VARMRT_ARGS3=VARMRT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('SO')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_SO, trees=3000, plots=500, &
           &sprouting=NSPSPE_SO, forests=MXFRCDS_SO, initialize=BLKINIT_SO, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.true., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_IE, &
           &BFVOL=BFVOL_FAMILY, &
           &BRATIO=BRATIO_SO, &
           &CCFCAL=CCFCAL_SO, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS6=DUBSCR_SO, &
           &DUNN=DUNN_SO, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECOCLS=ECOCLS_FAMILY, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_SO, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_SO, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_SO, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_SO, &
           &FMCONS=FMCONS_SO, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_SO, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_SO, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_FAMILY, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_FAMILY, &
           &HTCALC_ARGS7=HTCALC_SO, &
           &HTCONS=HTCONS_SO, &
           &HTDBH=HTDBH_SO, &
           &HTGF=HTGF_SO, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_FAMILY, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &R6CRWD=R6CRWD_VSO, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_RD, &
           &RDCMPR=RDCMPR_RD, &
           &RDDAM=RDDAM_RD, &
           &RDESCP=RDESCP_RD, &
           &RDESIN=RDESIN_RD, &
           &RDESTB=RDESTB_RD, &
           &RDIN=RDIN_RD, &
           &RDINIT=RDINIT_RD, &
           &RDKEY=RDKEY_RD, &
           &RDMN1=RDMN1_RD, &
           &RDMN2=RDMN2_RD, &
           &RDPPGT=RDPPGT_RD, &
           &RDPPPT=RDPPPT_RD, &
           &RDPR=RDPR_RD, &
           &RDPRIN=RDPRIN_RD, &
           &RDSTR=RDSTR_RD, &
           &RDTDEL=RDTDEL_RD, &
           &RDTREG=RDTREG_RD, &
           &RDTRES=RDTRES_RD, &
           &RDTRIP=RDTRIP_RD, &
           &RDTRP=RDTRP_RD, &
           &SICHG_ARGS3=SICHG_FAMILY, &
           &SITSET=SITSET_SO, &
           &SMHTGF_ARGS9=SMHTGF_SO, &
           &SNGCOE=SNGCOE_SO, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('TT')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_TT, trees=3000, plots=200, &
           &sprouting=NSPSPE_TT, forests=MXFRCDS_TT, initialize=BLKINIT_TT, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.true., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_IE, &
           &BADIST=BADIST_CR, &
           &BFVOL=BFVOL_FAMILY, &
           &BRATIO=BRATIO_TT, &
           &CCFCAL=CCFCAL_TT, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS6=DUBSCR_TT, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_FAMILY, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_TT, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_VUT, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_VUT, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FNDAG_ARGS5=FNDAG_UT, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_BASE, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_FAMILY, &
           &HTCONS=HTCONS_TT, &
           &HTDBH=HTDBH_STUB, &
           &HTGF=HTGF_TT, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_EM, &
           &MAICAL=MAICAL_BM, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &PVREF4_ARGS4=PVREF4_UT, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_RD, &
           &RDCMPR=RDCMPR_RD, &
           &RDDAM=RDDAM_RD, &
           &RDESCP=RDESCP_RD, &
           &RDESIN=RDESIN_RD, &
           &RDESTB=RDESTB_RD, &
           &RDIN=RDIN_RD, &
           &RDINIT=RDINIT_RD, &
           &RDKEY=RDKEY_RD, &
           &RDMN1=RDMN1_RD, &
           &RDMN2=RDMN2_RD, &
           &RDPPGT=RDPPGT_RD, &
           &RDPPPT=RDPPPT_RD, &
           &RDPR=RDPR_RD, &
           &RDPRIN=RDPRIN_RD, &
           &RDSTR=RDSTR_RD, &
           &RDTDEL=RDTDEL_RD, &
           &RDTREG=RDTREG_RD, &
           &RDTRES=RDTRES_RD, &
           &RDTRIP=RDTRIP_RD, &
           &RDTRP=RDTRP_RD, &
           &SITSET=SITSET_TT, &
           &SMDGF=SMDGF_TT, &
           &SMHTGF_ARGS7=SMHTGF_TT, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('UT')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_UT, trees=3000, plots=500, &
           &sprouting=NSPSPE_UT, forests=MXFRCDS_UT, initialize=BLKINIT_UT, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.true., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_IE, &
           &BADIST=BADIST_CR, &
           &BFVOL=BFVOL_FAMILY, &
           &BRATIO=BRATIO_UT, &
           &CCFCAL=CCFCAL_UT, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_IE, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS6=DUBSCR_UT, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_FAMILY, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_UT, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_VUT, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_VUT, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FNDAG_ARGS5=FNDAG_UT, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_BASE, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_FAMILY, &
           &HTCONS=HTCONS_UT, &
           &HTDBH=HTDBH_STUB, &
           &HTGF=HTGF_UT, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_FAMILY, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &PVREF4_ARGS4=PVREF4_UT, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_RD, &
           &RDCMPR=RDCMPR_RD, &
           &RDDAM=RDDAM_RD, &
           &RDESCP=RDESCP_RD, &
           &RDESIN=RDESIN_RD, &
           &RDESTB=RDESTB_RD, &
           &RDIN=RDIN_RD, &
           &RDINIT=RDINIT_RD, &
           &RDKEY=RDKEY_RD, &
           &RDMN1=RDMN1_RD, &
           &RDMN2=RDMN2_RD, &
           &RDPPGT=RDPPGT_RD, &
           &RDPPPT=RDPPPT_RD, &
           &RDPR=RDPR_RD, &
           &RDPRIN=RDPRIN_RD, &
           &RDSTR=RDSTR_RD, &
           &RDTDEL=RDTDEL_RD, &
           &RDTREG=RDTREG_RD, &
           &RDTRES=RDTRES_RD, &
           &RDTRIP=RDTRIP_RD, &
           &RDTRP=RDTRP_RD, &
           &SITSET=SITSET_UT, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('WC')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_WC, trees=3000, plots=500, &
           &sprouting=NSPSPE_WC, forests=MXFRCDS_WC, initialize=BLKINIT_WC, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.true., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_IE, &
           &BFVOL=BFVOL_FAMILY, &
           &BRATIO=BRATIO_WC, &
           &CCFCAL=CCFCAL_WC, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_FAMILY, &
           &CROWN=CROWN_FAMILY, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_WC, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS8=DUBSCR_WC, &
           &DUNN=DUNN_IE, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECOCLS=ECOCLS_FAMILY, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_WC, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_WC, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_BASE, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_FAMILY, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_FAMILY, &
           &HTCALC_ARGS6=HTCALC_WC, &
           &HTCONS=HTCONS_WC, &
           &HTDBH=HTDBH_WC, &
           &HTGF=HTGF_WC, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_FAMILY, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &PNFGS=PNFGS_FAMILY, &
           &PNWET=PNWET_FAMILY, &
           &R6CRWD=R6CRWD_VSO, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_RD, &
           &RDCMPR=RDCMPR_RD, &
           &RDDAM=RDDAM_RD, &
           &RDESCP=RDESCP_RD, &
           &RDESIN=RDESIN_RD, &
           &RDESTB=RDESTB_RD, &
           &RDIN=RDIN_RD, &
           &RDINIT=RDINIT_RD, &
           &RDKEY=RDKEY_RD, &
           &RDMN1=RDMN1_RD, &
           &RDMN2=RDMN2_RD, &
           &RDPPGT=RDPPGT_RD, &
           &RDPPPT=RDPPPT_RD, &
           &RDPR=RDPR_RD, &
           &RDPRIN=RDPRIN_RD, &
           &RDSTR=RDSTR_RD, &
           &RDTDEL=RDTDEL_RD, &
           &RDTREG=RDTREG_RD, &
           &RDTRES=RDTRES_RD, &
           &RDTRIP=RDTRIP_RD, &
           &RDTRP=RDTRP_RD, &
           &SICHG_ARGS3=SICHG_FAMILY, &
           &SITSET=SITSET_WC, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case ('WS')
      DEFAULT = VARIANT_DEFAULT( &
           &species=MAXSP_WS, trees=3000, plots=500, &
           &sprouting=NSPSPE_WS, forests=MXFRCDS_WS, initialize=BLKINIT_WS, &
           &metric=.false., climate=.true., cover=.true., economics=.true., &
           &fertilization=.true., mistletoe=.true., organon=.false., &
           &root_disease=.true., canadian_fire=.false., &
           &ASSPTN=ASSPTN_VSTRP, &
           &AUTSTK=AUTSTK_IE, &
           &BFVOL=BFVOL_VBASE, &
           &BRATIO=BRATIO_WS, &
           &CCFCAL=CCFCAL_WS, &
           &CFTOPK=CFTOPK_FAMILY, &
           &CFVOL=CFVOL_FAMILY, &
           &CLACTV=CLACTV_BASE, &
           &CLAUESTB=CLAUESTB_BASE, &
           &CLGET=CLGET_BASE, &
           &CLGMULT=CLGMULT_BASE, &
           &CLIN=CLIN_BASE, &
           &CLINIT=CLINIT_BASE, &
           &CLKEY=CLKEY_BASE, &
           &CLMAXDEN=CLMAXDEN_BASE, &
           &CLMORTS=CLMORTS_BASE, &
           &CLPUT=CLPUT_BASE, &
           &CLSETACTV=CLSETACTV_BASE, &
           &CLSPVIAB=CLSPVIAB_BASE, &
           &CLSSTK=CLSSTK_IE, &
           &CRCONS=CRCONS_WS, &
           &CROWN=CROWN_WS, &
           &CVBROW=CVBROW_VCOVR, &
           &CVCNOP=CVCNOP_COVR, &
           &CVGET=CVGET_PG, &
           &CVGO=CVGO_COVR, &
           &CVIN=CVIN_COVR, &
           &CVINIT=CVINIT_COVR, &
           &CVKEY=CVKEY_COVR, &
           &CVOUT=CVOUT_COVR, &
           &CVPUT=CVPUT_PG, &
           &CWCALC=CWCALC_VIE, &
           &DBSFMPF=DBSFMPF_FAMILY, &
           &DBSSTANDIN=DBSSTANDIN_FAMILY, &
           &DBSSUMRY2=DBSSUMRY2_VDBSQLITE, &
           &DBSSUMRY_ARGS30=DBSSUMRY_VDBSQLITE, &
           &DGBND=DGBND_WS, &
           &DISPLY=DISPLY_FAMILY, &
           &DUBSCR_ARGS8=DUBSCR_WS, &
           &DUNN=DUNN_WS, &
           &ECCALC=ECCALC_ECON, &
           &ECHARV=ECHARV_ECON, &
           &ECIN=ECIN_ECON, &
           &ECINIT=ECINIT_ECON, &
           &ECKEY=ECKEY_ECON, &
           &ECNGET=ECNGET_PG, &
           &ECNPUT=ECNPUT_PG, &
           &ECSETP=ECSETP_ECON, &
           &ECSTATUS=ECSTATUS_ECON, &
           &ECVOL=ECVOL_ECON, &
           &ESASID=ESASID_VSTRP, &
           &ESEZCR=ESEZCR_FAMILY, &
           &ESGENT=ESGENT_FAMILY, &
           &ESIN=ESIN_FAMILY, &
           &ESINIT=ESINIT_FAMILY, &
           &ESKEY=ESKEY_FAMILY, &
           &ESMSGS=ESMSGS_FAMILY, &
           &ESNOAU=ESNOAU_FAMILY, &
           &ESNUTR=ESNUTR_FAMILY, &
           &ESOUT=ESOUT_FAMILY, &
           &ESPREP_ARGS4=ESPREP_STRP, &
           &ESSPRT_ARGS4=ESSPRT_VSTRP, &
           &ESSUBH_ARGS9=ESSUBH_WS, &
           &ESTAB=ESTAB_STRP, &
           &ESTIME_ARGS2=ESTIME_ESTB, &
           &ESUCKR=ESUCKR_FAMILY, &
           &FFERT=FFERT_BASE, &
           &FFIN=FFIN_BASE, &
           &FINDAG=FINDAG_WS, &
           &FMCANC=FMCANC_STUB, &
           &FMCBA=FMCBA_FAMILY, &
           &FMCFIM=FMCFIM_STUB, &
           &FMCFMD=FMCFMD_WS, &
           &FMCONS=FMCONS_IE, &
           &FMCROW=FMCROW_FAMILY, &
           &FMCROWW=FMCROWW_FAMILY, &
           &FMFOUT=FMFOUT_FAMILY, &
           &FMIN=FMIN_FAMILY, &
           &FMKEY=FMKEY_FAMILY, &
           &FMKEYDMP=FMKEYDMP_FAMILY, &
           &FMKEYRDR=FMKEYRDR_FAMILY, &
           &FMPOFL=FMPOFL_FAMILY, &
           &FMPOFL_FMPTRH=FMPOFL_FMPTRH_FAMILY, &
           &FMPOFL_NPROB=FMPOFL_NPROB_FAMILY, &
           &FMSFALL=FMSFALL_FAMILY, &
           &FMSOUT=FMSOUT_FAMILY, &
           &FMSVL2=FMSVL2_BASE, &
           &FMSVOL=FMSVOL_BASE, &
           &FMVINIT=FMVINIT_FAMILY, &
           &FORKOD=FORKOD_FAMILY, &
           &FORMCL=FORMCL_BASE, &
           &FVSSTD=FVSSTD_FAMILY, &
           &GETDUNN=GETDUNN_WS, &
           &GETISPRETENDACTIVE=GETISPRETENDACTIVE_ECON, &
           &GETORGV=GETORGV_STUB, &
           &GRINIT=GRINIT_FAMILY, &
           &HABTYP_LEN10=HABTYP_FAMILY, &
           &HTCALC_ARGS7=HTCALC_WS, &
           &HTCONS=HTCONS_WS, &
           &HTDBH=HTDBH_WS, &
           &HTGF=HTGF_WS, &
           &INITRE=INITRE_FAMILY, &
           &LOGS_ARGS7=LOGS_FAMILY, &
           &MAICAL=MAICAL_FAMILY, &
           &MISACT=MISACT_MISTOE, &
           &MISCNT=MISCNT_MISTOE, &
           &MISCPF=MISCPF_MISTOE, &
           &MISDAM=MISDAM_MISTOE, &
           &MISDGF=MISDGF_MISTOE, &
           &MISGET=MISGET_MISTOE, &
           &MISHGF=MISHGF_MISTOE, &
           &MISIN=MISIN_FAMILY, &
           &MISIN0=MISIN0_FAMILY, &
           &MISINF=MISINF_MISTOE, &
           &MISINT=MISINT_FAMILY, &
           &MISKEY=MISKEY_FAMILY, &
           &MISMRT=MISMRT_MISTOE, &
           &MISPRT=MISPRT_FAMILY, &
           &MISPUT=MISPUT_MISTOE, &
           &MISPUTZ=MISPUTZ_MISTOE, &
           &MISRAN=MISRAN_MISTOE, &
           &MISTOE=MISTOE_FAMILY, &
           &MORCON=MORCON_VBASE, &
           &MORTS=MORTS_VBASE, &
           &MSCHGET=MSCHGET_MISTOE, &
           &MSCHPUT=MSCHPUT_MISTOE, &
           &MSPPGT=MSPPGT_MISTOE, &
           &MSPPPT=MSPPPT_MISTOE, &
           &NATCRS=NATCRS_VVOLUME, &
           &NSPREC=NSPREC_VSTRP, &
           &OBFVOL=OBFVOL_VVOLUME, &
           &OCFVOL=OCFVOL_VVOLUME, &
           &ORGTAB=ORGTAB_STUB, &
           &ORGTRIP=ORGTRIP_STUB, &
           &ORIN=ORIN_STUB, &
           &RCON=RCON_IE, &
           &RDATV=RDATV_RD, &
           &RDCMPR=RDCMPR_RD, &
           &RDDAM=RDDAM_RD, &
           &RDESCP=RDESCP_RD, &
           &RDESIN=RDESIN_RD, &
           &RDESTB=RDESTB_RD, &
           &RDIN=RDIN_RD, &
           &RDINIT=RDINIT_RD, &
           &RDKEY=RDKEY_RD, &
           &RDMN1=RDMN1_RD, &
           &RDMN2=RDMN2_RD, &
           &RDPPGT=RDPPGT_RD, &
           &RDPPPT=RDPPPT_RD, &
           &RDPR=RDPR_RD, &
           &RDPRIN=RDPRIN_RD, &
           &RDSTR=RDSTR_RD, &
           &RDTDEL=RDTDEL_RD, &
           &RDTREG=RDTREG_RD, &
           &RDTRES=RDTRES_RD, &
           &RDTRIP=RDTRIP_RD, &
           &RDTRP=RDTRP_RD, &
           &SICHG_ARGS3=SICHG_FAMILY, &
           &SITSET=SITSET_WS, &
           &SMHTGF_ARGS10=SMHTGF_WS, &
           &SNGCOE=SNGCOE_FAMILY, &
           &SPCTRN=SPCTRN_VIE, &
           &SPRTHT=SPRTHT_VSTRP, &
           &SUMOUT=SUMOUT_FAMILY, &
           &VARMRT_ARGS3=VARMRT_FAMILY, &
           &VOLEQDEF=VOLEQDEF_NVEL, &
           &VOLS=VOLS_FAMILY)
    case default
      FOUND = .false.
      return
    end select

  end subroutine LOOKUP_VARIANT_DEFAULT

  subroutine BIND_DEFAULT(DEFAULT)
    type(VARIANT_DEFAULT), intent(in) :: DEFAULT
    if (associated(DEFAULT%ASSPTN)) call ASSPTN_BIND(DEFAULT%ASSPTN)
    if (associated(DEFAULT%AUTSTK)) call AUTSTK_BIND(DEFAULT%AUTSTK)
    if (associated(DEFAULT%BADIST)) call BADIST_BIND(DEFAULT%BADIST)
    if (associated(DEFAULT%BALMOD_ARGS3)) call BALMOD_ARGS3_BIND(DEFAULT%BALMOD_ARGS3)
    if (associated(DEFAULT%BALMOD_ARGS6)) call BALMOD_ARGS6_BIND(DEFAULT%BALMOD_ARGS6)
    if (associated(DEFAULT%BFVOL)) call BFVOL_BIND(DEFAULT%BFVOL)
    if (associated(DEFAULT%BRATIO)) call BRATIO_BIND(DEFAULT%BRATIO)
    if (associated(DEFAULT%CCFCAL)) call CCFCAL_BIND(DEFAULT%CCFCAL)
    if (associated(DEFAULT%CFTOPK)) call CFTOPK_BIND(DEFAULT%CFTOPK)
    if (associated(DEFAULT%CFVOL)) call CFVOL_BIND(DEFAULT%CFVOL)
    if (associated(DEFAULT%CLACTV)) call CLACTV_BIND(DEFAULT%CLACTV)
    if (associated(DEFAULT%CLAUESTB)) call CLAUESTB_BIND(DEFAULT%CLAUESTB)
    if (associated(DEFAULT%CLGET)) call CLGET_BIND(DEFAULT%CLGET)
    if (associated(DEFAULT%CLGMULT)) call CLGMULT_BIND(DEFAULT%CLGMULT)
    if (associated(DEFAULT%CLIN)) call CLIN_BIND(DEFAULT%CLIN)
    if (associated(DEFAULT%CLINIT)) call CLINIT_BIND(DEFAULT%CLINIT)
    if (associated(DEFAULT%CLKEY)) call CLKEY_BIND(DEFAULT%CLKEY)
    if (associated(DEFAULT%CLMAXDEN)) call CLMAXDEN_BIND(DEFAULT%CLMAXDEN)
    if (associated(DEFAULT%CLMORTS)) call CLMORTS_BIND(DEFAULT%CLMORTS)
    if (associated(DEFAULT%CLPUT)) call CLPUT_BIND(DEFAULT%CLPUT)
    if (associated(DEFAULT%CLSETACTV)) call CLSETACTV_BIND(DEFAULT%CLSETACTV)
    if (associated(DEFAULT%CLSPVIAB)) call CLSPVIAB_BIND(DEFAULT%CLSPVIAB)
    if (associated(DEFAULT%CLSSTK)) call CLSSTK_BIND(DEFAULT%CLSSTK)
    if (associated(DEFAULT%CRCONS)) call CRCONS_BIND(DEFAULT%CRCONS)
    if (associated(DEFAULT%CROWN)) call CROWN_BIND(DEFAULT%CROWN)
    if (associated(DEFAULT%CVBROW)) call CVBROW_BIND(DEFAULT%CVBROW)
    if (associated(DEFAULT%CVCNOP)) call CVCNOP_BIND(DEFAULT%CVCNOP)
    if (associated(DEFAULT%CVGET)) call CVGET_BIND(DEFAULT%CVGET)
    if (associated(DEFAULT%CVGO)) call CVGO_BIND(DEFAULT%CVGO)
    if (associated(DEFAULT%CVIN)) call CVIN_BIND(DEFAULT%CVIN)
    if (associated(DEFAULT%CVINIT)) call CVINIT_BIND(DEFAULT%CVINIT)
    if (associated(DEFAULT%CVKEY)) call CVKEY_BIND(DEFAULT%CVKEY)
    if (associated(DEFAULT%CVOUT)) call CVOUT_BIND(DEFAULT%CVOUT)
    if (associated(DEFAULT%CVPUT)) call CVPUT_BIND(DEFAULT%CVPUT)
    if (associated(DEFAULT%CWCALC)) call CWCALC_BIND(DEFAULT%CWCALC)
    if (associated(DEFAULT%DBSFMPF)) call DBSFMPF_BIND(DEFAULT%DBSFMPF)
    if (associated(DEFAULT%DBSSTANDIN)) call DBSSTANDIN_BIND(DEFAULT%DBSSTANDIN)
    if (associated(DEFAULT%DBSSUMRY2)) call DBSSUMRY2_BIND(DEFAULT%DBSSUMRY2)
    if (associated(DEFAULT%DBSSUMRY_ARGS28)) call DBSSUMRY_ARGS28_BIND(DEFAULT%DBSSUMRY_ARGS28)
    if (associated(DEFAULT%DBSSUMRY_ARGS30)) call DBSSUMRY_ARGS30_BIND(DEFAULT%DBSSUMRY_ARGS30)
    if (associated(DEFAULT%DGBND)) call DGBND_BIND(DEFAULT%DGBND)
    if (associated(DEFAULT%DISPLY)) call DISPLY_BIND(DEFAULT%DISPLY)
    if (associated(DEFAULT%DUBSCR_ARGS2)) call DUBSCR_ARGS2_BIND(DEFAULT%DUBSCR_ARGS2)
    if (associated(DEFAULT%DUBSCR_ARGS5)) call DUBSCR_ARGS5_BIND(DEFAULT%DUBSCR_ARGS5)
    if (associated(DEFAULT%DUBSCR_ARGS6)) call DUBSCR_ARGS6_BIND(DEFAULT%DUBSCR_ARGS6)
    if (associated(DEFAULT%DUBSCR_ARGS8)) call DUBSCR_ARGS8_BIND(DEFAULT%DUBSCR_ARGS8)
    if (associated(DEFAULT%DUBSCR_ARGS8_BC)) call DUBSCR_ARGS8_BC_BIND(DEFAULT%DUBSCR_ARGS8_BC)
    if (associated(DEFAULT%DUNN)) call DUNN_BIND(DEFAULT%DUNN)
    if (associated(DEFAULT%ECCALC)) call ECCALC_BIND(DEFAULT%ECCALC)
    if (associated(DEFAULT%ECHARV)) call ECHARV_BIND(DEFAULT%ECHARV)
    if (associated(DEFAULT%ECIN)) call ECIN_BIND(DEFAULT%ECIN)
    if (associated(DEFAULT%ECINIT)) call ECINIT_BIND(DEFAULT%ECINIT)
    if (associated(DEFAULT%ECKEY)) call ECKEY_BIND(DEFAULT%ECKEY)
    if (associated(DEFAULT%ECNGET)) call ECNGET_BIND(DEFAULT%ECNGET)
    if (associated(DEFAULT%ECNPUT)) call ECNPUT_BIND(DEFAULT%ECNPUT)
    if (associated(DEFAULT%ECOCLS)) call ECOCLS_BIND(DEFAULT%ECOCLS)
    if (associated(DEFAULT%ECSETP)) call ECSETP_BIND(DEFAULT%ECSETP)
    if (associated(DEFAULT%ECSTATUS)) call ECSTATUS_BIND(DEFAULT%ECSTATUS)
    if (associated(DEFAULT%ECVOL)) call ECVOL_BIND(DEFAULT%ECVOL)
    if (associated(DEFAULT%ESADVH_ARGS7)) call ESADVH_ARGS7_BIND(DEFAULT%ESADVH_ARGS7)
    if (associated(DEFAULT%ESADVH_ARGS9)) call ESADVH_ARGS9_BIND(DEFAULT%ESADVH_ARGS9)
    if (associated(DEFAULT%ESASID)) call ESASID_BIND(DEFAULT%ESASID)
    if (associated(DEFAULT%ESDLAY)) call ESDLAY_BIND(DEFAULT%ESDLAY)
    if (associated(DEFAULT%ESEZCR)) call ESEZCR_BIND(DEFAULT%ESEZCR)
    if (associated(DEFAULT%ESFIXH)) call ESFIXH_BIND(DEFAULT%ESFIXH)
    if (associated(DEFAULT%ESGENT)) call ESGENT_BIND(DEFAULT%ESGENT)
    if (associated(DEFAULT%ESIN)) call ESIN_BIND(DEFAULT%ESIN)
    if (associated(DEFAULT%ESINIT)) call ESINIT_BIND(DEFAULT%ESINIT)
    if (associated(DEFAULT%ESKEY)) call ESKEY_BIND(DEFAULT%ESKEY)
    if (associated(DEFAULT%ESMSGS)) call ESMSGS_BIND(DEFAULT%ESMSGS)
    if (associated(DEFAULT%ESNOAU)) call ESNOAU_BIND(DEFAULT%ESNOAU)
    if (associated(DEFAULT%ESNSPE_ARGS5)) call ESNSPE_ARGS5_BIND(DEFAULT%ESNSPE_ARGS5)
    if (associated(DEFAULT%ESNSPE_ARGS5_AK)) call ESNSPE_ARGS5_AK_BIND(DEFAULT%ESNSPE_ARGS5_AK)
    if (associated(DEFAULT%ESNUTR)) call ESNUTR_BIND(DEFAULT%ESNUTR)
    if (associated(DEFAULT%ESOUT)) call ESOUT_BIND(DEFAULT%ESOUT)
    if (associated(DEFAULT%ESPADV_ARGS0)) call ESPADV_ARGS0_BIND(DEFAULT%ESPADV_ARGS0)
    if (associated(DEFAULT%ESPADV_ARGS1)) call ESPADV_ARGS1_BIND(DEFAULT%ESPADV_ARGS1)
    if (associated(DEFAULT%ESPREP_ARGS3)) call ESPREP_ARGS3_BIND(DEFAULT%ESPREP_ARGS3)
    if (associated(DEFAULT%ESPREP_ARGS4)) call ESPREP_ARGS4_BIND(DEFAULT%ESPREP_ARGS4)
    if (associated(DEFAULT%ESPSUB_ARGS0)) call ESPSUB_ARGS0_BIND(DEFAULT%ESPSUB_ARGS0)
    if (associated(DEFAULT%ESPSUB_ARGS1)) call ESPSUB_ARGS1_BIND(DEFAULT%ESPSUB_ARGS1)
    if (associated(DEFAULT%ESPXCS_ARGS0)) call ESPXCS_ARGS0_BIND(DEFAULT%ESPXCS_ARGS0)
    if (associated(DEFAULT%ESPXCS_ARGS1)) call ESPXCS_ARGS1_BIND(DEFAULT%ESPXCS_ARGS1)
    if (associated(DEFAULT%ESSPRT_ARGS4)) call ESSPRT_ARGS4_BIND(DEFAULT%ESSPRT_ARGS4)
    if (associated(DEFAULT%ESSPRT_ARGS5)) call ESSPRT_ARGS5_BIND(DEFAULT%ESSPRT_ARGS5)
    if (associated(DEFAULT%ESSUBH_ARGS11)) call ESSUBH_ARGS11_BIND(DEFAULT%ESSUBH_ARGS11)
    if (associated(DEFAULT%ESSUBH_ARGS7)) call ESSUBH_ARGS7_BIND(DEFAULT%ESSUBH_ARGS7)
    if (associated(DEFAULT%ESSUBH_ARGS9)) call ESSUBH_ARGS9_BIND(DEFAULT%ESSUBH_ARGS9)
    if (associated(DEFAULT%ESTAB)) call ESTAB_BIND(DEFAULT%ESTAB)
    if (associated(DEFAULT%ESTIME_ARGS0)) call ESTIME_ARGS0_BIND(DEFAULT%ESTIME_ARGS0)
    if (associated(DEFAULT%ESTIME_ARGS2)) call ESTIME_ARGS2_BIND(DEFAULT%ESTIME_ARGS2)
    if (associated(DEFAULT%ESTOCK_ARGS5)) call ESTOCK_ARGS5_BIND(DEFAULT%ESTOCK_ARGS5)
    if (associated(DEFAULT%ESTOCK_ARGS6)) call ESTOCK_ARGS6_BIND(DEFAULT%ESTOCK_ARGS6)
    if (associated(DEFAULT%ESTPP_ARGS2)) call ESTPP_ARGS2_BIND(DEFAULT%ESTPP_ARGS2)
    if (associated(DEFAULT%ESTPP_ARGS5)) call ESTPP_ARGS5_BIND(DEFAULT%ESTPP_ARGS5)
    if (associated(DEFAULT%ESUCKR)) call ESUCKR_BIND(DEFAULT%ESUCKR)
    if (associated(DEFAULT%ESXCSH_ARGS5)) call ESXCSH_ARGS5_BIND(DEFAULT%ESXCSH_ARGS5)
    if (associated(DEFAULT%ESXCSH_ARGS6)) call ESXCSH_ARGS6_BIND(DEFAULT%ESXCSH_ARGS6)
    if (associated(DEFAULT%FFERT)) call FFERT_BIND(DEFAULT%FFERT)
    if (associated(DEFAULT%FFIN)) call FFIN_BIND(DEFAULT%FFIN)
    if (associated(DEFAULT%FINDAG)) call FINDAG_BIND(DEFAULT%FINDAG)
    if (associated(DEFAULT%FMCANC)) call FMCANC_BIND(DEFAULT%FMCANC)
    if (associated(DEFAULT%FMCBA)) call FMCBA_BIND(DEFAULT%FMCBA)
    if (associated(DEFAULT%FMCFIM)) call FMCFIM_BIND(DEFAULT%FMCFIM)
    if (associated(DEFAULT%FMCFMD)) call FMCFMD_BIND(DEFAULT%FMCFMD)
    if (associated(DEFAULT%FMCONS)) call FMCONS_BIND(DEFAULT%FMCONS)
    if (associated(DEFAULT%FMCROW)) call FMCROW_BIND(DEFAULT%FMCROW)
    if (associated(DEFAULT%FMCROWW)) call FMCROWW_BIND(DEFAULT%FMCROWW)
    if (associated(DEFAULT%FMFOUT)) call FMFOUT_BIND(DEFAULT%FMFOUT)
    if (associated(DEFAULT%FMIN)) call FMIN_BIND(DEFAULT%FMIN)
    if (associated(DEFAULT%FMKEY)) call FMKEY_BIND(DEFAULT%FMKEY)
    if (associated(DEFAULT%FMKEYDMP)) call FMKEYDMP_BIND(DEFAULT%FMKEYDMP)
    if (associated(DEFAULT%FMKEYRDR)) call FMKEYRDR_BIND(DEFAULT%FMKEYRDR)
    if (associated(DEFAULT%FMPOFL)) call FMPOFL_BIND(DEFAULT%FMPOFL)
    if (associated(DEFAULT%FMPOFL_FMPTRH)) call FMPOFL_FMPTRH_BIND(DEFAULT%FMPOFL_FMPTRH)
    if (associated(DEFAULT%FMPOFL_NPROB)) call FMPOFL_NPROB_BIND(DEFAULT%FMPOFL_NPROB)
    if (associated(DEFAULT%FMSFALL)) call FMSFALL_BIND(DEFAULT%FMSFALL)
    if (associated(DEFAULT%FMSOUT)) call FMSOUT_BIND(DEFAULT%FMSOUT)
    if (associated(DEFAULT%FMSVL2)) call FMSVL2_BIND(DEFAULT%FMSVL2)
    if (associated(DEFAULT%FMSVOL)) call FMSVOL_BIND(DEFAULT%FMSVOL)
    if (associated(DEFAULT%FMVINIT)) call FMVINIT_BIND(DEFAULT%FMVINIT)
    if (associated(DEFAULT%FNDAG_ARGS5)) call FNDAG_ARGS5_BIND(DEFAULT%FNDAG_ARGS5)
    if (associated(DEFAULT%FNDAG_ARGS7)) call FNDAG_ARGS7_BIND(DEFAULT%FNDAG_ARGS7)
    if (associated(DEFAULT%FORKOD)) call FORKOD_BIND(DEFAULT%FORKOD)
    if (associated(DEFAULT%FORMCL)) call FORMCL_BIND(DEFAULT%FORMCL)
    if (associated(DEFAULT%FVSSTD)) call FVSSTD_BIND(DEFAULT%FVSSTD)
    if (associated(DEFAULT%GETDUNN)) call GETDUNN_BIND(DEFAULT%GETDUNN)
    if (associated(DEFAULT%GETISPRETENDACTIVE)) call GETISPRETENDACTIVE_BIND(DEFAULT%GETISPRETENDACTIVE)
    if (associated(DEFAULT%GETORGV)) call GETORGV_BIND(DEFAULT%GETORGV)
    if (associated(DEFAULT%GRINIT)) call GRINIT_BIND(DEFAULT%GRINIT)
    if (associated(DEFAULT%HABTYP_LEN10)) call HABTYP_LEN10_BIND(DEFAULT%HABTYP_LEN10)
    if (associated(DEFAULT%HABTYP_LEN20)) call HABTYP_LEN20_BIND(DEFAULT%HABTYP_LEN20)
    if (associated(DEFAULT%HTCALC_ARGS11)) call HTCALC_ARGS11_BIND(DEFAULT%HTCALC_ARGS11)
    if (associated(DEFAULT%HTCALC_ARGS14)) call HTCALC_ARGS14_BIND(DEFAULT%HTCALC_ARGS14)
    if (associated(DEFAULT%HTCALC_ARGS6)) call HTCALC_ARGS6_BIND(DEFAULT%HTCALC_ARGS6)
    if (associated(DEFAULT%HTCALC_ARGS7)) call HTCALC_ARGS7_BIND(DEFAULT%HTCALC_ARGS7)
    if (associated(DEFAULT%HTCALC_ARGS8)) call HTCALC_ARGS8_BIND(DEFAULT%HTCALC_ARGS8)
    if (associated(DEFAULT%HTCONS)) call HTCONS_BIND(DEFAULT%HTCONS)
    if (associated(DEFAULT%HTDBH)) call HTDBH_BIND(DEFAULT%HTDBH)
    if (associated(DEFAULT%HTGF)) call HTGF_BIND(DEFAULT%HTGF)
    if (associated(DEFAULT%INITRE)) call INITRE_BIND(DEFAULT%INITRE)
    if (associated(DEFAULT%LOGS_ARGS10)) call LOGS_ARGS10_BIND(DEFAULT%LOGS_ARGS10)
    if (associated(DEFAULT%LOGS_ARGS7)) call LOGS_ARGS7_BIND(DEFAULT%LOGS_ARGS7)
    if (associated(DEFAULT%MAICAL)) call MAICAL_BIND(DEFAULT%MAICAL)
    if (associated(DEFAULT%MISACT)) call MISACT_BIND(DEFAULT%MISACT)
    if (associated(DEFAULT%MISCNT)) call MISCNT_BIND(DEFAULT%MISCNT)
    if (associated(DEFAULT%MISCPF)) call MISCPF_BIND(DEFAULT%MISCPF)
    if (associated(DEFAULT%MISDAM)) call MISDAM_BIND(DEFAULT%MISDAM)
    if (associated(DEFAULT%MISDGF)) call MISDGF_BIND(DEFAULT%MISDGF)
    if (associated(DEFAULT%MISGET)) call MISGET_BIND(DEFAULT%MISGET)
    if (associated(DEFAULT%MISHGF)) call MISHGF_BIND(DEFAULT%MISHGF)
    if (associated(DEFAULT%MISIN)) call MISIN_BIND(DEFAULT%MISIN)
    if (associated(DEFAULT%MISIN0)) call MISIN0_BIND(DEFAULT%MISIN0)
    if (associated(DEFAULT%MISINF)) call MISINF_BIND(DEFAULT%MISINF)
    if (associated(DEFAULT%MISINT)) call MISINT_BIND(DEFAULT%MISINT)
    if (associated(DEFAULT%MISKEY)) call MISKEY_BIND(DEFAULT%MISKEY)
    if (associated(DEFAULT%MISMRT)) call MISMRT_BIND(DEFAULT%MISMRT)
    if (associated(DEFAULT%MISPRT)) call MISPRT_BIND(DEFAULT%MISPRT)
    if (associated(DEFAULT%MISPUT)) call MISPUT_BIND(DEFAULT%MISPUT)
    if (associated(DEFAULT%MISPUTZ)) call MISPUTZ_BIND(DEFAULT%MISPUTZ)
    if (associated(DEFAULT%MISRAN)) call MISRAN_BIND(DEFAULT%MISRAN)
    if (associated(DEFAULT%MISTOE)) call MISTOE_BIND(DEFAULT%MISTOE)
    if (associated(DEFAULT%MORCON)) call MORCON_BIND(DEFAULT%MORCON)
    if (associated(DEFAULT%MORTS)) call MORTS_BIND(DEFAULT%MORTS)
    if (associated(DEFAULT%MSCHGET)) call MSCHGET_BIND(DEFAULT%MSCHGET)
    if (associated(DEFAULT%MSCHPUT)) call MSCHPUT_BIND(DEFAULT%MSCHPUT)
    if (associated(DEFAULT%MSPPGT)) call MSPPGT_BIND(DEFAULT%MSPPGT)
    if (associated(DEFAULT%MSPPPT)) call MSPPPT_BIND(DEFAULT%MSPPPT)
    if (associated(DEFAULT%NATCRS)) call NATCRS_BIND(DEFAULT%NATCRS)
    if (associated(DEFAULT%NATCRS_ARGS13)) call NATCRS_ARGS13_BIND(DEFAULT%NATCRS_ARGS13)
    if (associated(DEFAULT%NBOLT)) call NBOLT_BIND(DEFAULT%NBOLT)
    if (associated(DEFAULT%NSPREC)) call NSPREC_BIND(DEFAULT%NSPREC)
    if (associated(DEFAULT%OBFVOL)) call OBFVOL_BIND(DEFAULT%OBFVOL)
    if (associated(DEFAULT%OCFVOL)) call OCFVOL_BIND(DEFAULT%OCFVOL)
    if (associated(DEFAULT%ORGTAB)) call ORGTAB_BIND(DEFAULT%ORGTAB)
    if (associated(DEFAULT%ORGTRIP)) call ORGTRIP_BIND(DEFAULT%ORGTRIP)
    if (associated(DEFAULT%ORIN)) call ORIN_BIND(DEFAULT%ORIN)
    if (associated(DEFAULT%PNFGS)) call PNFGS_BIND(DEFAULT%PNFGS)
    if (associated(DEFAULT%PNWET)) call PNWET_BIND(DEFAULT%PNWET)
    if (associated(DEFAULT%PVREF1_ARGS3)) call PVREF1_ARGS3_BIND(DEFAULT%PVREF1_ARGS3)
    if (associated(DEFAULT%PVREF1_ARGS6)) call PVREF1_ARGS6_BIND(DEFAULT%PVREF1_ARGS6)
    if (associated(DEFAULT%PVREF4_ARGS3)) call PVREF4_ARGS3_BIND(DEFAULT%PVREF4_ARGS3)
    if (associated(DEFAULT%PVREF4_ARGS4)) call PVREF4_ARGS4_BIND(DEFAULT%PVREF4_ARGS4)
    if (associated(DEFAULT%R6CRWD)) call R6CRWD_BIND(DEFAULT%R6CRWD)
    if (associated(DEFAULT%RCON)) call RCON_BIND(DEFAULT%RCON)
    if (associated(DEFAULT%RDATV)) call RDATV_BIND(DEFAULT%RDATV)
    if (associated(DEFAULT%RDCMPR)) call RDCMPR_BIND(DEFAULT%RDCMPR)
    if (associated(DEFAULT%RDDAM)) call RDDAM_BIND(DEFAULT%RDDAM)
    if (associated(DEFAULT%RDESCP)) call RDESCP_BIND(DEFAULT%RDESCP)
    if (associated(DEFAULT%RDESIN)) call RDESIN_BIND(DEFAULT%RDESIN)
    if (associated(DEFAULT%RDESTB)) call RDESTB_BIND(DEFAULT%RDESTB)
    if (associated(DEFAULT%RDIN)) call RDIN_BIND(DEFAULT%RDIN)
    if (associated(DEFAULT%RDINIT)) call RDINIT_BIND(DEFAULT%RDINIT)
    if (associated(DEFAULT%RDKEY)) call RDKEY_BIND(DEFAULT%RDKEY)
    if (associated(DEFAULT%RDMN1)) call RDMN1_BIND(DEFAULT%RDMN1)
    if (associated(DEFAULT%RDMN2)) call RDMN2_BIND(DEFAULT%RDMN2)
    if (associated(DEFAULT%RDPPGT)) call RDPPGT_BIND(DEFAULT%RDPPGT)
    if (associated(DEFAULT%RDPPPT)) call RDPPPT_BIND(DEFAULT%RDPPPT)
    if (associated(DEFAULT%RDPR)) call RDPR_BIND(DEFAULT%RDPR)
    if (associated(DEFAULT%RDPRIN)) call RDPRIN_BIND(DEFAULT%RDPRIN)
    if (associated(DEFAULT%RDSTR)) call RDSTR_BIND(DEFAULT%RDSTR)
    if (associated(DEFAULT%RDTDEL)) call RDTDEL_BIND(DEFAULT%RDTDEL)
    if (associated(DEFAULT%RDTREG)) call RDTREG_BIND(DEFAULT%RDTREG)
    if (associated(DEFAULT%RDTRES)) call RDTRES_BIND(DEFAULT%RDTRES)
    if (associated(DEFAULT%RDTRIP)) call RDTRIP_BIND(DEFAULT%RDTRIP)
    if (associated(DEFAULT%RDTRP)) call RDTRP_BIND(DEFAULT%RDTRP)
    if (associated(DEFAULT%SICHG_ARGS3)) call SICHG_ARGS3_BIND(DEFAULT%SICHG_ARGS3)
    if (associated(DEFAULT%SICHG_ARGS4)) call SICHG_ARGS4_BIND(DEFAULT%SICHG_ARGS4)
    if (associated(DEFAULT%SITSET)) call SITSET_BIND(DEFAULT%SITSET)
    if (associated(DEFAULT%SMDGF)) call SMDGF_BIND(DEFAULT%SMDGF)
    if (associated(DEFAULT%SMHTGF_ARGS10)) call SMHTGF_ARGS10_BIND(DEFAULT%SMHTGF_ARGS10)
    if (associated(DEFAULT%SMHTGF_ARGS11)) call SMHTGF_ARGS11_BIND(DEFAULT%SMHTGF_ARGS11)
    if (associated(DEFAULT%SMHTGF_ARGS5)) call SMHTGF_ARGS5_BIND(DEFAULT%SMHTGF_ARGS5)
    if (associated(DEFAULT%SMHTGF_ARGS7)) call SMHTGF_ARGS7_BIND(DEFAULT%SMHTGF_ARGS7)
    if (associated(DEFAULT%SMHTGF_ARGS8)) call SMHTGF_ARGS8_BIND(DEFAULT%SMHTGF_ARGS8)
    if (associated(DEFAULT%SMHTGF_ARGS8_EC)) call SMHTGF_ARGS8_EC_BIND(DEFAULT%SMHTGF_ARGS8_EC)
    if (associated(DEFAULT%SMHTGF_ARGS9)) call SMHTGF_ARGS9_BIND(DEFAULT%SMHTGF_ARGS9)
    if (associated(DEFAULT%SNGCOE)) call SNGCOE_BIND(DEFAULT%SNGCOE)
    if (associated(DEFAULT%SPCTRN)) call SPCTRN_BIND(DEFAULT%SPCTRN)
    if (associated(DEFAULT%SPRTHT)) call SPRTHT_BIND(DEFAULT%SPRTHT)
    if (associated(DEFAULT%SUMOUT)) call SUMOUT_BIND(DEFAULT%SUMOUT)
    if (associated(DEFAULT%VARMRT_ARGS3)) call VARMRT_ARGS3_BIND(DEFAULT%VARMRT_ARGS3)
    if (associated(DEFAULT%VARMRT_ARGS4)) call VARMRT_ARGS4_BIND(DEFAULT%VARMRT_ARGS4)
    if (associated(DEFAULT%VOLEQDEF)) call VOLEQDEF_BIND(DEFAULT%VOLEQDEF)
    if (associated(DEFAULT%VOLS)) call VOLS_BIND(DEFAULT%VOLS)
  end subroutine BIND_DEFAULT

end module VARIANT_DEFAULTS_MOD
