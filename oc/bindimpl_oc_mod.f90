!==========================!
!   oc : bindimpl_oc_mod   !
!==========================!
! OC $Id$
! Binds the OC implementations of the dispatched equation families (MOD12 +
! SP10) to their dispatchers in dispatch/. BLKINIT calls BINDIMPL_OC first,
! when the program or library is loaded, so every dispatcher is bound before
! any model routine runs. Each binding is checked: the implementation must
! have the interface the dispatcher declares.
module BINDIMPL_OC_MOD
  implicit none
  private
  public :: BINDIMPL_OC

contains

  subroutine BINDIMPL_OC()
    use BFVOL_MOD, only: BFVOL_BIND
    use BRATIO_MOD, only: BRATIO_BIND
    use CCFCAL_MOD, only: CCFCAL_BIND
    use CFTOPK_MOD, only: CFTOPK_BIND
    use CFVOL_MOD, only: CFVOL_BIND
    use CROWN_MOD, only: CRCONS_BIND, CROWN_BIND
    use CUTSTK_MOD, only: AUTSTK_BIND, CLSSTK_BIND, CUTSTK_BIND
    use CWCALC_MOD, only: CWCALC_BIND
    use DBSFMPF_MOD, only: DBSFMPF_BIND
    use DBSSTANDIN_MOD, only: DBSSTANDIN_BIND
    use DBSSUMRY_MOD, only: DBSSUMRY2_BIND, DBSSUMRY_ARGS30_BIND
    use DGBND_MOD, only: DGBND_BIND
    use DISPLY_MOD, only: DISPLY_BIND
    use DUBSCR_MOD, only: DUBSCR_ARGS8_BIND
    use DUNN_MOD, only: DUNN_BIND, GETDUNN_BIND
    use ECOCLS_MOD, only: ECOCLS_BIND
    use FINDAG_MOD, only: FINDAG_BIND
    use FORKOD_MOD, only: FORKOD_BIND
    use FORMCL_MOD, only: FORMCL_BIND
    use FVSSTD_MOD, only: FVSSTD_BIND
    use GRINIT_MOD, only: GRINIT_BIND
    use HABTYP_MOD, only: HABTYP_LEN10_BIND
    use HTCALC_MOD, only: HTCALC_ARGS7_BIND
    use HTGF_MOD, only: HTCONS_BIND, HTGF_BIND
    use INITRE_MOD, only: INITRE_BIND
    use LOGS_MOD, only: LOGS_ARGS7_BIND
    use MAICAL_MOD, only: MAICAL_BIND
    use MORTS_MOD, only: MORCON_BIND, MORTS_BIND
    use R6CRWD_MOD, only: R6CRWD_BIND
    use RCON_MOD, only: RCON_BIND
    use SICHG_MOD, only: SICHG_ARGS3_BIND
    use SITSET_MOD, only: SITSET_BIND
    use SMHTGF_MOD, only: SMHTGF_ARGS11_BIND
    use SPCTRN_MOD, only: SPCTRN_BIND
    use SUMOUT_MOD, only: SUMOUT_BIND
    use VARMRT_MOD, only: VARMRT_ARGS3_BIND
    use BFVOL_WC_MOD, only: BFVOL_WC
    use BRATIO_CA_MOD, only: BRATIO_CA
    use CCFCAL_CA_MOD, only: CCFCAL_CA
    use CFTOPK_IE_MOD, only: CFTOPK_IE
    use CFVOL_IE_MOD, only: CFVOL_IE
    use CROWN_CA_MOD, only: CRCONS_CA, CROWN_CA
    use CUTSTK_IE_MOD, only: AUTSTK_IE, CLSSTK_IE, CUTSTK_IE
    use CWCALC_VIE_MOD, only: CWCALC_VIE
    use DBSFMPF_VDBSQLITE_MOD, only: DBSFMPF_VDBSQLITE
    use DBSSTANDIN_VDBSQLITE_MOD, only: DBSSTANDIN_VDBSQLITE
    use DBSSUMRY_VDBSQLITE_MOD, only: DBSSUMRY2_VDBSQLITE, DBSSUMRY_VDBSQLITE
    use DGBND_IE_MOD, only: DGBND_IE
    use DISPLY_VBASE_MOD, only: DISPLY_VBASE
    use DUBSCR_CA_MOD, only: DUBSCR_CA
    use DUNN_VBASE_MOD, only: DUNN_VBASE, GETDUNN_VBASE
    use ECOCLS_CA_MOD, only: ECOCLS_CA
    use FINDAG_CA_MOD, only: FINDAG_CA
    use FORKOD_CA_MOD, only: FORKOD_CA
    use FORMCL_FVS_CA_MOD, only: FORMCL_FVS_CA
    use FVSSTD_VBASE_MOD, only: FVSSTD_VBASE
    use GRINIT_OC_MOD, only: GRINIT_OC
    use HABTYP_CA_MOD, only: HABTYP_CA
    use HTCALC_CA_MOD, only: HTCALC_CA
    use HTGF_OC_MOD, only: HTCONS_OC, HTGF_OC
    use INITRE_VBASE_MOD, only: INITRE_VBASE
    use LOGS_VBASE_MOD, only: LOGS_VBASE
    use MAICAL_KT_MOD, only: MAICAL_KT
    use MORTS_VBASE_MOD, only: MORCON_VBASE, MORTS_VBASE
    use R6CRWD_VSO_MOD, only: R6CRWD_VSO
    use RCON_IE_MOD, only: RCON_IE
    use SICHG_CA_MOD, only: SICHG_CA
    use SITSET_OC_MOD, only: SITSET_OC
    use SMHTGF_CA_MOD, only: SMHTGF_CA
    use SPCTRN_VIE_MOD, only: SPCTRN_VIE
    use SUMOUT_VBASE_MOD, only: SUMOUT_VBASE
    use VARMRT_CA_MOD, only: VARMRT_CA
    implicit none

    call BFVOL_BIND(BFVOL_WC)
    call BRATIO_BIND(BRATIO_CA)
    call CCFCAL_BIND(CCFCAL_CA)
    call CFTOPK_BIND(CFTOPK_IE)
    call CFVOL_BIND(CFVOL_IE)
    call CRCONS_BIND(CRCONS_CA)
    call CROWN_BIND(CROWN_CA)
    call AUTSTK_BIND(AUTSTK_IE)
    call CLSSTK_BIND(CLSSTK_IE)
    call CUTSTK_BIND(CUTSTK_IE)
    call CWCALC_BIND(CWCALC_VIE)
    call DBSFMPF_BIND(DBSFMPF_VDBSQLITE)
    call DBSSTANDIN_BIND(DBSSTANDIN_VDBSQLITE)
    call DBSSUMRY2_BIND(DBSSUMRY2_VDBSQLITE)
    call DBSSUMRY_ARGS30_BIND(DBSSUMRY_VDBSQLITE)
    call DGBND_BIND(DGBND_IE)
    call DISPLY_BIND(DISPLY_VBASE)
    call DUBSCR_ARGS8_BIND(DUBSCR_CA)
    call DUNN_BIND(DUNN_VBASE)
    call GETDUNN_BIND(GETDUNN_VBASE)
    call ECOCLS_BIND(ECOCLS_CA)
    call FINDAG_BIND(FINDAG_CA)
    call FORKOD_BIND(FORKOD_CA)
    call FORMCL_BIND(FORMCL_FVS_CA)
    call FVSSTD_BIND(FVSSTD_VBASE)
    call GRINIT_BIND(GRINIT_OC)
    call HABTYP_LEN10_BIND(HABTYP_CA)
    call HTCALC_ARGS7_BIND(HTCALC_CA)
    call HTCONS_BIND(HTCONS_OC)
    call HTGF_BIND(HTGF_OC)
    call INITRE_BIND(INITRE_VBASE)
    call LOGS_ARGS7_BIND(LOGS_VBASE)
    call MAICAL_BIND(MAICAL_KT)
    call MORCON_BIND(MORCON_VBASE)
    call MORTS_BIND(MORTS_VBASE)
    call R6CRWD_BIND(R6CRWD_VSO)
    call RCON_BIND(RCON_IE)
    call SICHG_ARGS3_BIND(SICHG_CA)
    call SITSET_BIND(SITSET_OC)
    call SMHTGF_ARGS11_BIND(SMHTGF_CA)
    call SPCTRN_BIND(SPCTRN_VIE)
    call SUMOUT_BIND(SUMOUT_VBASE)
    call VARMRT_ARGS3_BIND(VARMRT_CA)
  end subroutine BINDIMPL_OC

end module BINDIMPL_OC_MOD
