!==========================!
!   tt : bindimpl_tt_mod   !
!==========================!
! TT $Id$
! Binds the TT implementations of the dispatched equation families (MOD12 +
! SP10) to their dispatchers in dispatch/. BLKINIT calls BINDIMPL_TT first,
! when the program or library is loaded, so every dispatcher is bound before
! any model routine runs. Each binding is checked: the implementation must
! have the interface the dispatcher declares.
module BINDIMPL_TT_MOD
  implicit none
  private
  public :: BINDIMPL_TT

contains

  subroutine BINDIMPL_TT()
    use BADIST_MOD, only: BADIST_BIND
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
    use FINDAG_MOD, only: FINDAG_BIND
    use FNDAG_MOD, only: FNDAG_ARGS5_BIND
    use FORKOD_MOD, only: FORKOD_BIND
    use FORMCL_MOD, only: FORMCL_BIND
    use FVSSTD_MOD, only: FVSSTD_BIND
    use GRINIT_MOD, only: GRINIT_BIND
    use HABTYP_MOD, only: HABTYP_LEN10_BIND
    use HTGF_MOD, only: HTCONS_BIND, HTGF_BIND
    use INITRE_MOD, only: INITRE_BIND
    use LOGS_MOD, only: LOGS_ARGS7_BIND
    use MAICAL_MOD, only: MAICAL_BIND
    use MORTS_MOD, only: MORCON_BIND, MORTS_BIND
    use PVREF4_MOD, only: PVREF4_ARGS4_BIND
    use RCON_MOD, only: RCON_BIND
    use SITSET_MOD, only: SITSET_BIND
    use SMDGF_MOD, only: SMDGF_BIND
    use SMHTGF_MOD, only: SMHTGF_ARGS7_BIND
    use SPCTRN_MOD, only: SPCTRN_BIND
    use SUMOUT_MOD, only: SUMOUT_BIND
    use BADIST_CR_MOD, only: BADIST_CR
    use BFVOL_UT_MOD, only: BFVOL_UT
    use BRATIO_TT_MOD, only: BRATIO_TT
    use CCFCAL_TT_MOD, only: CCFCAL_TT
    use CFTOPK_IE_MOD, only: CFTOPK_IE
    use CFVOL_IE_MOD, only: CFVOL_IE
    use CROWN_TT_MOD, only: CRCONS_TT, CROWN_TT
    use CUTSTK_IE_MOD, only: AUTSTK_IE, CLSSTK_IE, CUTSTK_IE
    use CWCALC_VIE_MOD, only: CWCALC_VIE
    use DBSFMPF_VDBSQLITE_MOD, only: DBSFMPF_VDBSQLITE
    use DBSSTANDIN_VDBSQLITE_MOD, only: DBSSTANDIN_VDBSQLITE
    use DBSSUMRY_VDBSQLITE_MOD, only: DBSSUMRY2_VDBSQLITE, DBSSUMRY_VDBSQLITE
    use DGBND_IE_MOD, only: DGBND_IE
    use DISPLY_VBASE_MOD, only: DISPLY_VBASE
    use DUBSCR_TT_MOD, only: DUBSCR_TT
    use DUNN_IE_MOD, only: DUNN_IE
    use FINDAG_TT_MOD, only: FINDAG_TT
    use FNDAG_UT_MOD, only: FNDAG_UT
    use FORKOD_TT_MOD, only: FORKOD_TT
    use FORMCL_BASE_MOD, only: FORMCL_BASE
    use FVSSTD_VBASE_MOD, only: FVSSTD_VBASE
    use GRINIT_TT_MOD, only: GRINIT_TT
    use HABTYP_UT_MOD, only: HABTYP_UT
    use HTGF_TT_MOD, only: HTCONS_TT, HTGF_TT
    use INITRE_VBASE_MOD, only: INITRE_VBASE
    use LOGS_EM_MOD, only: LOGS_EM
    use MAICAL_BM_MOD, only: MAICAL_BM
    use MORTS_VBASE_MOD, only: MORCON_VBASE, MORTS_VBASE
    use PVREF4_UT_MOD, only: PVREF4_UT
    use RCON_IE_MOD, only: RCON_IE
    use SITSET_TT_MOD, only: SITSET_TT
    use SMDGF_TT_MOD, only: SMDGF_TT
    use SMHTGF_TT_MOD, only: SMHTGF_TT
    use SPCTRN_VIE_MOD, only: SPCTRN_VIE
    use SUMOUT_VBASE_MOD, only: SUMOUT_VBASE
    implicit none

    call BADIST_BIND(BADIST_CR)
    call BFVOL_BIND(BFVOL_UT)
    call BRATIO_BIND(BRATIO_TT)
    call CCFCAL_BIND(CCFCAL_TT)
    call CFTOPK_BIND(CFTOPK_IE)
    call CFVOL_BIND(CFVOL_IE)
    call CRCONS_BIND(CRCONS_TT)
    call CROWN_BIND(CROWN_TT)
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
    call DUBSCR_ARGS6_BIND(DUBSCR_TT)
    call DUNN_BIND(DUNN_IE)
    call FINDAG_BIND(FINDAG_TT)
    call FNDAG_ARGS5_BIND(FNDAG_UT)
    call FORKOD_BIND(FORKOD_TT)
    call FORMCL_BIND(FORMCL_BASE)
    call FVSSTD_BIND(FVSSTD_VBASE)
    call GRINIT_BIND(GRINIT_TT)
    call HABTYP_LEN10_BIND(HABTYP_UT)
    call HTCONS_BIND(HTCONS_TT)
    call HTGF_BIND(HTGF_TT)
    call INITRE_BIND(INITRE_VBASE)
    call LOGS_ARGS7_BIND(LOGS_EM)
    call MAICAL_BIND(MAICAL_BM)
    call MORCON_BIND(MORCON_VBASE)
    call MORTS_BIND(MORTS_VBASE)
    call PVREF4_ARGS4_BIND(PVREF4_UT)
    call RCON_BIND(RCON_IE)
    call SITSET_BIND(SITSET_TT)
    call SMDGF_BIND(SMDGF_TT)
    call SMHTGF_ARGS7_BIND(SMHTGF_TT)
    call SPCTRN_BIND(SPCTRN_VIE)
    call SUMOUT_BIND(SUMOUT_VBASE)
  end subroutine BINDIMPL_TT

end module BINDIMPL_TT_MOD
