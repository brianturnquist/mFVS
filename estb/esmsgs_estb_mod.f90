!===================!
!   estb : esmsgs   !
!===================!
! ESTB $Id$
! AK, CI, EM, IE, KT implementation of ESMSGS (SP09 + MOD14), renamed
! ESMSGS_ESTB. Each of these variants' BINDIMPL routine binds it to the
! dispatcher in dispatch/esmsgs_mod.f90 when the program is loaded; callers use
! the dispatcher. The bodies are unchanged.
module ESMSGS_ESTB_MOD
  implicit none
  private
  public :: ESMSGS_ESTB

contains

  subroutine ESMSGS_ESTB (JOREGT)
    implicit none

    !     CALLED FROM ESIN TO PRINT HABITAT TYPE GROUPS FOR THE
    !     REGENERATION ESTABLISHMENT MODEL.

    ! Variables
    integer :: JOREGT

    write(JOREGT,100)
    100 format('HABITAT TYPE GROUPS USED IN THE REGENERATION',&
         &' ESTABLISHMENT MODEL',//,'GROUP   HABITAT TYPES',/,&
         &'-----   ',34('-'),/,&
         &'   1    PSME/ VAGL, LIBO, VACA',/,&
         &'   2    PSME/ CARU, CAGE, GRASS',/,&
         &'   3    PSME/ PHMA, ACGL',/,&
         &'   4    PSME/ SYAL, SPBE, SYOR, ARUV, ARCO',/,&
         &'   5    ABGR/ LIBO, CLUN-XETE',/,&
         &'   6    ABGR/ XETE, VAGL, COOC, VACA',/,&
         &'   7    ABGR/ CLUN (EXCEPT CLUN-XETE)',/,&
         &'   8    ABGR/ SPBE, ACGL, PHMA, ASCA, SETR',/,&
         &'   9    THPL/ ALL',/,&
         &'  10    TSHE/ ALL',/,&
         &'  11    ABLA/ VAGL, VASC, VACA',/,&
         &'  12    ABLA/ XETE, LIBO',/,&
         &'  13    ABLA/ CLUN, GATR',/,&
         &'  14    ABLA/ CAGE, CARU, ACGL, SPBE',/,&
         &'  15    ABLA/ MEFE, ALSI',/,&
         &'        TSME/ CLUN, XETE, MEFE, STAM',/,&
         &'  16    ABLA/ CACA, STAM, LUHI')
    return
  end subroutine ESMSGS_ESTB

end module ESMSGS_ESTB_MOD
