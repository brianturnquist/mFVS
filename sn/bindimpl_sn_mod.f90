!==========================!
!   sn : bindimpl_sn_mod   !
!==========================!
! SN $Id$
! Binds the SN implementations of the dispatched equation families (MOD12 +
! SP10) to their dispatchers in dispatch/. BLKINIT calls BINDIMPL_SN first,
! when the program or library is loaded, so every dispatcher is bound before
! any model routine runs. Each binding is checked: the implementation must
! have the interface the dispatcher declares.
module BINDIMPL_SN_MOD
  implicit none
  private
  public :: BINDIMPL_SN

contains

  subroutine BINDIMPL_SN()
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
    use DUBSCR_MOD, only: DUBSCR_ARGS2_BIND
    use DUNN_MOD, only: DUNN_BIND
    use FINDAG_MOD, only: FINDAG_BIND
    use FORKOD_MOD, only: FORKOD_BIND
    use FORMCL_MOD, only: FORMCL_BIND
    use FVSSTD_MOD, only: FVSSTD_BIND
    use GRINIT_MOD, only: GRINIT_BIND
    use HABTYP_MOD, only: HABTYP_LEN10_BIND
    use HTCALC_MOD, only: HTCALC_ARGS8_BIND
    use HTGF_MOD, only: HTCONS_BIND, HTGF_BIND
    use INITRE_MOD, only: INITRE_BIND
    use LOGS_MOD, only: LOGS_ARGS10_BIND
    use MAICAL_MOD, only: MAICAL_BIND
    use MORTS_MOD, only: MORCON_BIND, MORTS_BIND
    use NBOLT_MOD, only: NBOLT_BIND
    use RCON_MOD, only: RCON_BIND
    use SITSET_MOD, only: SITSET_BIND
    use SPCTRN_MOD, only: SPCTRN_BIND
    use SUMOUT_MOD, only: SUMOUT_BIND
    use VARMRT_MOD, only: VARMRT_ARGS3_BIND
    use BFVOL_LS_MOD, only: BFVOL_LS
    use BRATIO_SN_MOD, only: BRATIO_SN
    use CCFCAL_LS_MOD, only: CCFCAL_LS
    use CFTOPK_IE_MOD, only: CFTOPK_IE
    use CFVOL_LS_MOD, only: CFVOL_LS
    use CROWN_SN_MOD, only: CRCONS_SN, CROWN_SN
    use CUTSTK_IE_MOD, only: AUTSTK_IE, CLSSTK_IE, CUTSTK_IE
    use CWCALC_LS_MOD, only: CWCALC_LS
    use DBSFMPF_VDBSQLITE_MOD, only: DBSFMPF_VDBSQLITE
    use DBSSTANDIN_VDBSQLITE_MOD, only: DBSSTANDIN_VDBSQLITE
    use DBSSUMRY_VDBSQLITE_MOD, only: DBSSUMRY2_VDBSQLITE, DBSSUMRY_VDBSQLITE
    use DGBND_SN_MOD, only: DGBND_SN
    use DISPLY_VBASE_MOD, only: DISPLY_VBASE
    use DUBSCR_SN_MOD, only: DUBSCR_SN
    use DUNN_IE_MOD, only: DUNN_IE
    use FINDAG_SN_MOD, only: FINDAG_SN
    use FORKOD_SN_MOD, only: FORKOD_SN
    use FORMCL_BASE_MOD, only: FORMCL_BASE
    use FVSSTD_VBASE_MOD, only: FVSSTD_VBASE
    use GRINIT_SN_MOD, only: GRINIT_SN
    use HABTYP_SN_MOD, only: HABTYP_SN
    use HTCALC_SN_MOD, only: HTCALC_SN
    use HTGF_SN_MOD, only: HTCONS_SN, HTGF_SN
    use INITRE_VBASE_MOD, only: INITRE_VBASE
    use LOGS_NC_MOD, only: LOGS_NC
    use MAICAL_KT_MOD, only: MAICAL_KT
    use MORTS_VBASE_MOD, only: MORCON_VBASE, MORTS_VBASE
    use NBOLT_SN_MOD, only: NBOLT_SN
    use RCON_IE_MOD, only: RCON_IE
    use SITSET_SN_MOD, only: SITSET_SN
    use SPCTRN_VLS_MOD, only: SPCTRN_VLS
    use SUMOUT_VBASE_MOD, only: SUMOUT_VBASE
    use VARMRT_SN_MOD, only: VARMRT_SN
    implicit none

    call BFVOL_BIND(BFVOL_LS)
    call BRATIO_BIND(BRATIO_SN)
    call CCFCAL_BIND(CCFCAL_LS)
    call CFTOPK_BIND(CFTOPK_IE)
    call CFVOL_BIND(CFVOL_LS)
    call CRCONS_BIND(CRCONS_SN)
    call CROWN_BIND(CROWN_SN)
    call AUTSTK_BIND(AUTSTK_IE)
    call CLSSTK_BIND(CLSSTK_IE)
    call CUTSTK_BIND(CUTSTK_IE)
    call CWCALC_BIND(CWCALC_LS)
    call DBSFMPF_BIND(DBSFMPF_VDBSQLITE)
    call DBSSTANDIN_BIND(DBSSTANDIN_VDBSQLITE)
    call DBSSUMRY2_BIND(DBSSUMRY2_VDBSQLITE)
    call DBSSUMRY_ARGS30_BIND(DBSSUMRY_VDBSQLITE)
    call DGBND_BIND(DGBND_SN)
    call DISPLY_BIND(DISPLY_VBASE)
    call DUBSCR_ARGS2_BIND(DUBSCR_SN)
    call DUNN_BIND(DUNN_IE)
    call FINDAG_BIND(FINDAG_SN)
    call FORKOD_BIND(FORKOD_SN)
    call FORMCL_BIND(FORMCL_BASE)
    call FVSSTD_BIND(FVSSTD_VBASE)
    call GRINIT_BIND(GRINIT_SN)
    call HABTYP_LEN10_BIND(HABTYP_SN)
    call HTCALC_ARGS8_BIND(HTCALC_SN)
    call HTCONS_BIND(HTCONS_SN)
    call HTGF_BIND(HTGF_SN)
    call INITRE_BIND(INITRE_VBASE)
    call LOGS_ARGS10_BIND(LOGS_NC)
    call MAICAL_BIND(MAICAL_KT)
    call MORCON_BIND(MORCON_VBASE)
    call MORTS_BIND(MORTS_VBASE)
    call NBOLT_BIND(NBOLT_SN)
    call RCON_BIND(RCON_IE)
    call SITSET_BIND(SITSET_SN)
    call SPCTRN_BIND(SPCTRN_VLS)
    call SUMOUT_BIND(SUMOUT_VBASE)
    call VARMRT_ARGS3_BIND(VARMRT_SN)
  end subroutine BINDIMPL_SN

end module BINDIMPL_SN_MOD
