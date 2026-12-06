!============================================!
!   Print establishment habitat type groups   !
!============================================!
! ESIN prints the same heading for both establishment models. The
! full ESTB model follows it with its 16 habitat groups. Keep the
! short format's final slash and the full format's continuation in
! their original places so the report keeps the same records.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365 (MRG01).
!   ESMSGS_ESTB  estb/esmsgs.f  AK, CI, EM, IE, KT
!   ESMSGS_STRP  strp/esmsgs.f  BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS
module ESMSGS_FAMILY_MOD
  implicit none
  private
  public :: ESMSGS_FAMILY

  character(len=*), parameter :: ESMSGS_HEADING = &
       &"('HABITAT TYPE GROUPS USED IN THE REGENERATION'," // &
       &"' ESTABLISHMENT MODEL',//,'GROUP   HABITAT TYPES',/,'-----   ',34('-'),/"
  character(len=*), parameter :: ESMSGS_STRP = ESMSGS_HEADING // ")"
  character(len=*), parameter :: ESMSGS_ESTB = ESMSGS_HEADING // &
       &"," // &
       &"'   1    PSME/ VAGL, LIBO, VACA',/," // &
       &"'   2    PSME/ CARU, CAGE, GRASS',/," // &
       &"'   3    PSME/ PHMA, ACGL',/," // &
       &"'   4    PSME/ SYAL, SPBE, SYOR, ARUV, ARCO',/," // &
       &"'   5    ABGR/ LIBO, CLUN-XETE',/," // &
       &"'   6    ABGR/ XETE, VAGL, COOC, VACA',/," // &
       &"'   7    ABGR/ CLUN (EXCEPT CLUN-XETE)',/," // &
       &"'   8    ABGR/ SPBE, ACGL, PHMA, ASCA, SETR',/," // &
       &"'   9    THPL/ ALL',/," // &
       &"'  10    TSHE/ ALL',/," // &
       &"'  11    ABLA/ VAGL, VASC, VACA',/," // &
       &"'  12    ABLA/ XETE, LIBO',/," // &
       &"'  13    ABLA/ CLUN, GATR',/," // &
       &"'  14    ABLA/ CAGE, CARU, ACGL, SPBE',/," // &
       &"'  15    ABLA/ MEFE, ALSI',/," // &
       &"'        TSME/ CLUN, XETE, MEFE, STAM',/," // &
       &"'  16    ABLA/ CACA, STAM, LUHI')"

contains

  subroutine ESMSGS_FAMILY(JOREGT)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    integer :: JOREGT

    select case (CFG_VARIANTCD)
    case ('AK','CI','EM','IE','KT')
      call WRITE_HABITAT_GROUPS(ESMSGS_ESTB)
    case ('BC','BM','CA','CR','CS','EC','LS','NC','NE','OC','ON','OP','PN','SN','SO','TT','UT','WC','WS')
      call WRITE_HABITAT_GROUPS(ESMSGS_STRP)
    case default
      call DISPATCH_UNBOUND('ESMSGS_FAMILY')
    end select

  contains

    subroutine WRITE_HABITAT_GROUPS(REPORT_FORMAT)
      implicit none
      character(len=*), intent(in) :: REPORT_FORMAT

      write (JOREGT,REPORT_FORMAT)
    end subroutine WRITE_HABITAT_GROUPS

  end subroutine ESMSGS_FAMILY

end module ESMSGS_FAMILY_MOD
