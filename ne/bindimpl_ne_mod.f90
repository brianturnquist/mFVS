!==========================!
!   ne : bindimpl_ne_mod   !
!==========================!
! NE $Id$
! Binds the NE implementations of the dispatched equation families (MOD12 +
! SP10) to their dispatchers in dispatch/. BLKINIT calls BINDIMPL_NE first,
! when the program or library is loaded, so every dispatcher is bound before
! any model routine runs. Each binding is checked: the implementation must
! have the interface the dispatcher declares.
module BINDIMPL_NE_MOD
  implicit none
  private
  public :: BINDIMPL_NE

contains

  subroutine BINDIMPL_NE()
    use BADIST_MOD, only: BADIST_BIND
    use BALMOD_MOD, only: BALMOD_ARGS3_BIND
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
    use DUNN_MOD, only: DUNN_BIND
    use FINDAG_MOD, only: FINDAG_BIND
    use FORKOD_MOD, only: FORKOD_BIND
    use FORMCL_MOD, only: FORMCL_BIND
    use FVSSTD_MOD, only: FVSSTD_BIND
    use GRINIT_MOD, only: GRINIT_BIND
    use HABTYP_MOD, only: HABTYP_LEN10_BIND
    use HTCALC_MOD, only: HTCALC_ARGS11_BIND
    use HTGF_MOD, only: HTCONS_BIND, HTGF_BIND
    use INITRE_MOD, only: INITRE_BIND
    use LOGS_MOD, only: LOGS_ARGS7_BIND
    use MAICAL_MOD, only: MAICAL_BIND
    use MORTS_MOD, only: MORCON_BIND, MORTS_BIND
    use NBOLT_MOD, only: NBOLT_BIND
    use RCON_MOD, only: RCON_BIND
    use SITSET_MOD, only: SITSET_BIND
    use SPCTRN_MOD, only: SPCTRN_BIND
    use SUMOUT_MOD, only: SUMOUT_BIND
    use VARMRT_MOD, only: VARMRT_ARGS3_BIND
    use BADIST_NE_MOD, only: BADIST_NE
    use BALMOD_NE_MOD, only: BALMOD_NE
    use BFVOL_LS_MOD, only: BFVOL_LS
    use BRATIO_KT_MOD, only: BRATIO_KT
    use CCFCAL_LS_MOD, only: CCFCAL_LS
    use CFTOPK_IE_MOD, only: CFTOPK_IE
    use CFVOL_LS_MOD, only: CFVOL_LS
    use CROWN_NE_MOD, only: CRCONS_NE, CROWN_NE
    use CUTSTK_NE_MOD, only: AUTSTK_NE, CLSSTK_NE, CUTSTK_NE
    use CWCALC_LS_MOD, only: CWCALC_LS
    use DBSFMPF_VDBSQLITE_MOD, only: DBSFMPF_VDBSQLITE
    use DBSSTANDIN_VDBSQLITE_MOD, only: DBSSTANDIN_VDBSQLITE
    use DBSSUMRY_VDBSQLITE_MOD, only: DBSSUMRY2_VDBSQLITE, DBSSUMRY_VDBSQLITE
    use DGBND_IE_MOD, only: DGBND_IE
    use DISPLY_VBASE_MOD, only: DISPLY_VBASE
    use DUNN_IE_MOD, only: DUNN_IE
    use FINDAG_NE_MOD, only: FINDAG_NE
    use FORKOD_NE_MOD, only: FORKOD_NE
    use FORMCL_BASE_MOD, only: FORMCL_BASE
    use FVSSTD_VBASE_MOD, only: FVSSTD_VBASE
    use GRINIT_LS_MOD, only: GRINIT_LS
    use HABTYP_AK_MOD, only: HABTYP_AK
    use HTCALC_LS_MOD, only: HTCALC_LS
    use HTGF_LS_MOD, only: HTCONS_LS, HTGF_LS
    use INITRE_VBASE_MOD, only: INITRE_VBASE
    use LOGS_VBASE_MOD, only: LOGS_VBASE
    use MAICAL_KT_MOD, only: MAICAL_KT
    use MORTS_VBASE_MOD, only: MORCON_VBASE, MORTS_VBASE
    use NBOLT_NE_MOD, only: NBOLT_NE
    use RCON_IE_MOD, only: RCON_IE
    use SITSET_NE_MOD, only: SITSET_NE
    use SPCTRN_VLS_MOD, only: SPCTRN_VLS
    use SUMOUT_VBASE_MOD, only: SUMOUT_VBASE
    use VARMRT_VBASE_MOD, only: VARMRT_VBASE
    implicit none

    call BADIST_BIND(BADIST_NE)
    call BALMOD_ARGS3_BIND(BALMOD_NE)
    call BFVOL_BIND(BFVOL_LS)
    call BRATIO_BIND(BRATIO_KT)
    call CCFCAL_BIND(CCFCAL_LS)
    call CFTOPK_BIND(CFTOPK_IE)
    call CFVOL_BIND(CFVOL_LS)
    call CRCONS_BIND(CRCONS_NE)
    call CROWN_BIND(CROWN_NE)
    call AUTSTK_BIND(AUTSTK_NE)
    call CLSSTK_BIND(CLSSTK_NE)
    call CUTSTK_BIND(CUTSTK_NE)
    call CWCALC_BIND(CWCALC_LS)
    call DBSFMPF_BIND(DBSFMPF_VDBSQLITE)
    call DBSSTANDIN_BIND(DBSSTANDIN_VDBSQLITE)
    call DBSSUMRY2_BIND(DBSSUMRY2_VDBSQLITE)
    call DBSSUMRY_ARGS30_BIND(DBSSUMRY_VDBSQLITE)
    call DGBND_BIND(DGBND_IE)
    call DISPLY_BIND(DISPLY_VBASE)
    call DUNN_BIND(DUNN_IE)
    call FINDAG_BIND(FINDAG_NE)
    call FORKOD_BIND(FORKOD_NE)
    call FORMCL_BIND(FORMCL_BASE)
    call FVSSTD_BIND(FVSSTD_VBASE)
    call GRINIT_BIND(GRINIT_LS)
    call HABTYP_LEN10_BIND(HABTYP_AK)
    call HTCALC_ARGS11_BIND(HTCALC_LS)
    call HTCONS_BIND(HTCONS_LS)
    call HTGF_BIND(HTGF_LS)
    call INITRE_BIND(INITRE_VBASE)
    call LOGS_ARGS7_BIND(LOGS_VBASE)
    call MAICAL_BIND(MAICAL_KT)
    call MORCON_BIND(MORCON_VBASE)
    call MORTS_BIND(MORTS_VBASE)
    call NBOLT_BIND(NBOLT_NE)
    call RCON_BIND(RCON_IE)
    call SITSET_BIND(SITSET_NE)
    call SPCTRN_BIND(SPCTRN_VLS)
    call SUMOUT_BIND(SUMOUT_VBASE)
    call VARMRT_ARGS3_BIND(VARMRT_VBASE)
  end subroutine BINDIMPL_NE

end module BINDIMPL_NE_MOD
