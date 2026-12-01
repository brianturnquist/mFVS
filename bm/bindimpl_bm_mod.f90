!==========================!
!   bm : bindimpl_bm_mod   !
!==========================!
! BM $Id$
! Binds the BM implementations of the dispatched equation families (MOD12 +
! SP10) to their dispatchers in dispatch/. BLKINIT calls BINDIMPL_BM first,
! when the program or library is loaded, so every dispatcher is bound before
! any model routine runs. Each binding is checked: the implementation must
! have the interface the dispatcher declares.
module BINDIMPL_BM_MOD
  implicit none
  private
  public :: BINDIMPL_BM

contains

  subroutine BINDIMPL_BM()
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
    use DUBSCR_MOD, only: DUBSCR_ARGS6_BIND
    use DUNN_MOD, only: DUNN_BIND
    use ECOCLS_MOD, only: ECOCLS_BIND
    use FINDAG_MOD, only: FINDAG_BIND
    use FORKOD_MOD, only: FORKOD_BIND
    use FORMCL_MOD, only: FORMCL_BIND
    use FVSSTD_MOD, only: FVSSTD_BIND
    use GRINIT_MOD, only: GRINIT_BIND
    use HABTYP_MOD, only: HABTYP_LEN10_BIND
    use HTCALC_MOD, only: HTCALC_ARGS6_BIND
    use HTGF_MOD, only: HTCONS_BIND, HTGF_BIND
    use INITRE_MOD, only: INITRE_BIND
    use LOGS_MOD, only: LOGS_ARGS7_BIND
    use MAICAL_MOD, only: MAICAL_BIND
    use MORTS_MOD, only: MORCON_BIND, MORTS_BIND
    use RCON_MOD, only: RCON_BIND
    use SICHG_MOD, only: SICHG_ARGS3_BIND
    use SITSET_MOD, only: SITSET_BIND
    use SMHTGF_MOD, only: SMHTGF_ARGS8_BIND
    use SPCTRN_MOD, only: SPCTRN_BIND
    use SUMOUT_MOD, only: SUMOUT_BIND
    use BFVOL_BM_MOD, only: BFVOL_BM
    use BRATIO_BM_MOD, only: BRATIO_BM
    use CCFCAL_BM_MOD, only: CCFCAL_BM
    use CFTOPK_IE_MOD, only: CFTOPK_IE
    use CFVOL_IE_MOD, only: CFVOL_IE
    use CROWN_BM_MOD, only: CRCONS_BM, CROWN_BM
    use CUTSTK_IE_MOD, only: AUTSTK_IE, CLSSTK_IE, CUTSTK_IE
    use CWCALC_VIE_MOD, only: CWCALC_VIE
    use DBSFMPF_VDBSQLITE_MOD, only: DBSFMPF_VDBSQLITE
    use DBSSTANDIN_VDBSQLITE_MOD, only: DBSSTANDIN_VDBSQLITE
    use DBSSUMRY_VDBSQLITE_MOD, only: DBSSUMRY2_VDBSQLITE, DBSSUMRY_VDBSQLITE
    use DGBND_IE_MOD, only: DGBND_IE
    use DISPLY_VBASE_MOD, only: DISPLY_VBASE
    use DUBSCR_BM_MOD, only: DUBSCR_BM
    use DUNN_IE_MOD, only: DUNN_IE
    use ECOCLS_BM_MOD, only: ECOCLS_BM
    use FINDAG_BM_MOD, only: FINDAG_BM
    use FORKOD_BM_MOD, only: FORKOD_BM
    use FORMCL_FVS_BM_MOD, only: FORMCL_FVS_BM
    use FVSSTD_VBASE_MOD, only: FVSSTD_VBASE
    use GRINIT_BM_MOD, only: GRINIT_BM
    use HABTYP_BM_MOD, only: HABTYP_BM
    use HTCALC_BM_MOD, only: HTCALC_BM
    use HTGF_BM_MOD, only: HTCONS_BM, HTGF_BM
    use INITRE_VBASE_MOD, only: INITRE_VBASE
    use LOGS_EM_MOD, only: LOGS_EM
    use MAICAL_BM_MOD, only: MAICAL_BM
    use MORTS_VBASE_MOD, only: MORCON_VBASE, MORTS_VBASE
    use RCON_IE_MOD, only: RCON_IE
    use SICHG_BM_MOD, only: SICHG_BM
    use SITSET_BM_MOD, only: SITSET_BM
    use SMHTGF_BM_MOD, only: SMHTGF_BM
    use SPCTRN_VIE_MOD, only: SPCTRN_VIE
    use SUMOUT_VBASE_MOD, only: SUMOUT_VBASE
    implicit none

    call BFVOL_BIND(BFVOL_BM)
    call BRATIO_BIND(BRATIO_BM)
    call CCFCAL_BIND(CCFCAL_BM)
    call CFTOPK_BIND(CFTOPK_IE)
    call CFVOL_BIND(CFVOL_IE)
    call CRCONS_BIND(CRCONS_BM)
    call CROWN_BIND(CROWN_BM)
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
    call DUBSCR_ARGS6_BIND(DUBSCR_BM)
    call DUNN_BIND(DUNN_IE)
    call ECOCLS_BIND(ECOCLS_BM)
    call FINDAG_BIND(FINDAG_BM)
    call FORKOD_BIND(FORKOD_BM)
    call FORMCL_BIND(FORMCL_FVS_BM)
    call FVSSTD_BIND(FVSSTD_VBASE)
    call GRINIT_BIND(GRINIT_BM)
    call HABTYP_LEN10_BIND(HABTYP_BM)
    call HTCALC_ARGS6_BIND(HTCALC_BM)
    call HTCONS_BIND(HTCONS_BM)
    call HTGF_BIND(HTGF_BM)
    call INITRE_BIND(INITRE_VBASE)
    call LOGS_ARGS7_BIND(LOGS_EM)
    call MAICAL_BIND(MAICAL_BM)
    call MORCON_BIND(MORCON_VBASE)
    call MORTS_BIND(MORTS_VBASE)
    call RCON_BIND(RCON_IE)
    call SICHG_ARGS3_BIND(SICHG_BM)
    call SITSET_BIND(SITSET_BM)
    call SMHTGF_ARGS8_BIND(SMHTGF_BM)
    call SPCTRN_BIND(SPCTRN_VIE)
    call SUMOUT_BIND(SUMOUT_VBASE)
  end subroutine BINDIMPL_BM

end module BINDIMPL_BM_MOD
