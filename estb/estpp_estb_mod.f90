!=========================================!
!   Predict regenerating trees per plot   !
!=========================================!
! ESTB $Id$
! CI, EM, IE, KT implementation of ESTPP (SP09 + MOD14), renamed ESTPP_ESTB.
! Each of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/estpp_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module ESTPP_ESTB_MOD
  implicit none
  private
  public :: ESTPP_ESTB

contains

  subroutine ESTPP_ESTB (VAL,TPP)
    use ESCOMN_MOD, only: IHAB, BWAF, REGT, SLO, XCOS, XSIN
    implicit none

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    real    :: TPP,VAL,BB,CC

    !     CALCULATION OF TREES PER STOCKED PLOT.

    BB = 0.697061 +.715825*XCOS -.203452*XSIN -2.762848*SLO&
         &+.041235*REGT +.031435*BWAF
    if (IHAB.gt.4.and.IHAB.lt.9) BB = BB+.294473
    if (IHAB.eq.9.or.IHAB.eq.10) BB = BB+1.237000
    if (IHAB.gt.10) BB = BB+.465788
    BB = EXP(BB)

    CC = 0.6836

    TPP = ((-(ALOG(1.0-VAL)))**(1.0/CC)) *BB   +0.9
    return
  end subroutine ESTPP_ESTB

end module ESTPP_ESTB_MOD
