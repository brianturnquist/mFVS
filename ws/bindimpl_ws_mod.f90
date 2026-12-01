!==========================!
!   ws : bindimpl_ws_mod   !
!==========================!
! WS $Id$
! Binds the WS implementations of the dispatched equation families (MOD12 +
! SP10) to their dispatchers in dispatch/. BLKINIT calls BINDIMPL_WS first,
! when the program or library is loaded, so every dispatcher is bound before
! any model routine runs. Each binding is checked: the implementation must
! have the interface the dispatcher declares.
module BINDIMPL_WS_MOD
  implicit none
  private
  public :: BINDIMPL_WS

contains

  subroutine BINDIMPL_WS()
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
    use RCON_MOD, only: RCON_BIND
    use SICHG_MOD, only: SICHG_ARGS3_BIND
    use SITSET_MOD, only: SITSET_BIND
    use SMHTGF_MOD, only: SMHTGF_ARGS10_BIND
    use SPCTRN_MOD, only: SPCTRN_BIND
    use SUMOUT_MOD, only: SUMOUT_BIND
    use VARMRT_MOD, only: VARMRT_ARGS3_BIND
    use BFVOL_VBASE_MOD, only: BFVOL_VBASE
    use BRATIO_WS_MOD, only: BRATIO_WS
    use CCFCAL_WS_MOD, only: CCFCAL_WS
    use CFTOPK_IE_MOD, only: CFTOPK_IE
    use CFVOL_IE_MOD, only: CFVOL_IE
    use CROWN_WS_MOD, only: CRCONS_WS, CROWN_WS
    use CUTSTK_IE_MOD, only: AUTSTK_IE, CLSSTK_IE, CUTSTK_IE
    use CWCALC_VIE_MOD, only: CWCALC_VIE
    use DBSFMPF_VDBSQLITE_MOD, only: DBSFMPF_VDBSQLITE
    use DBSSTANDIN_VDBSQLITE_MOD, only: DBSSTANDIN_VDBSQLITE
    use DBSSUMRY_VDBSQLITE_MOD, only: DBSSUMRY2_VDBSQLITE, DBSSUMRY_VDBSQLITE
    use DGBND_WS_MOD, only: DGBND_WS
    use DISPLY_VBASE_MOD, only: DISPLY_VBASE
    use DUBSCR_WS_MOD, only: DUBSCR_WS
    use DUNN_WS_MOD, only: DUNN_WS, GETDUNN_WS
    use FINDAG_WS_MOD, only: FINDAG_WS
    use FORKOD_WS_MOD, only: FORKOD_WS
    use FORMCL_BASE_MOD, only: FORMCL_BASE
    use FVSSTD_VBASE_MOD, only: FVSSTD_VBASE
    use GRINIT_WS_MOD, only: GRINIT_WS
    use HABTYP_WS_MOD, only: HABTYP_WS
    use HTCALC_WS_MOD, only: HTCALC_WS
    use HTGF_WS_MOD, only: HTCONS_WS, HTGF_WS
    use INITRE_VBASE_MOD, only: INITRE_VBASE
    use LOGS_WS_MOD, only: LOGS_WS
    use MAICAL_KT_MOD, only: MAICAL_KT
    use MORTS_VBASE_MOD, only: MORCON_VBASE, MORTS_VBASE
    use RCON_IE_MOD, only: RCON_IE
    use SICHG_WS_MOD, only: SICHG_WS
    use SITSET_WS_MOD, only: SITSET_WS
    use SMHTGF_WS_MOD, only: SMHTGF_WS
    use SPCTRN_VIE_MOD, only: SPCTRN_VIE
    use SUMOUT_VBASE_MOD, only: SUMOUT_VBASE
    use VARMRT_WS_MOD, only: VARMRT_WS
    implicit none

    call BFVOL_BIND(BFVOL_VBASE)
    call BRATIO_BIND(BRATIO_WS)
    call CCFCAL_BIND(CCFCAL_WS)
    call CFTOPK_BIND(CFTOPK_IE)
    call CFVOL_BIND(CFVOL_IE)
    call CRCONS_BIND(CRCONS_WS)
    call CROWN_BIND(CROWN_WS)
    call AUTSTK_BIND(AUTSTK_IE)
    call CLSSTK_BIND(CLSSTK_IE)
    call CUTSTK_BIND(CUTSTK_IE)
    call CWCALC_BIND(CWCALC_VIE)
    call DBSFMPF_BIND(DBSFMPF_VDBSQLITE)
    call DBSSTANDIN_BIND(DBSSTANDIN_VDBSQLITE)
    call DBSSUMRY2_BIND(DBSSUMRY2_VDBSQLITE)
    call DBSSUMRY_ARGS30_BIND(DBSSUMRY_VDBSQLITE)
    call DGBND_BIND(DGBND_WS)
    call DISPLY_BIND(DISPLY_VBASE)
    call DUBSCR_ARGS8_BIND(DUBSCR_WS)
    call DUNN_BIND(DUNN_WS)
    call GETDUNN_BIND(GETDUNN_WS)
    call FINDAG_BIND(FINDAG_WS)
    call FORKOD_BIND(FORKOD_WS)
    call FORMCL_BIND(FORMCL_BASE)
    call FVSSTD_BIND(FVSSTD_VBASE)
    call GRINIT_BIND(GRINIT_WS)
    call HABTYP_LEN10_BIND(HABTYP_WS)
    call HTCALC_ARGS7_BIND(HTCALC_WS)
    call HTCONS_BIND(HTCONS_WS)
    call HTGF_BIND(HTGF_WS)
    call INITRE_BIND(INITRE_VBASE)
    call LOGS_ARGS7_BIND(LOGS_WS)
    call MAICAL_BIND(MAICAL_KT)
    call MORCON_BIND(MORCON_VBASE)
    call MORTS_BIND(MORTS_VBASE)
    call RCON_BIND(RCON_IE)
    call SICHG_ARGS3_BIND(SICHG_WS)
    call SITSET_BIND(SITSET_WS)
    call SMHTGF_ARGS10_BIND(SMHTGF_WS)
    call SPCTRN_BIND(SPCTRN_VIE)
    call SUMOUT_BIND(SUMOUT_VBASE)
    call VARMRT_ARGS3_BIND(VARMRT_WS)
  end subroutine BINDIMPL_WS

end module BINDIMPL_WS_MOD
