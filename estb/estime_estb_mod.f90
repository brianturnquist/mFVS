!=============================!
!   Set regeneration timing   !
!=============================!
! ESTB $Id$
! BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO,
! TT, UT, WC, WS implementation of ESTIME (SP09 + MOD14), renamed ESTIME_ESTB.
! Each of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/estime_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module ESTIME_ESTB_MOD
  implicit none
  private
  public :: ESTIME_ESTB

contains

  subroutine ESTIME_ESTB (IEVTYR,KDT)
    use ESCOMN_MOD, only: BWAF, BWB4, REGT, SQBWAF, SQREGT, TIME
    use ESWSBW_MOD, only: NBWHST, IBWHST
    implicit none

    !     CALLED FROM ESTAB.

    !     SHARED BY THE ESTB AND STRP REGENERATION MODELS. THE SPECIES
    !     PROBABILITY ARRAYS IN ESCOM2 ARE NOT USED BY THIS TIMING ROUTINE.

    !     IEVTYR= A YEAR OF INTEREST.  THE DATA OF DISTURBANCE OR SITE
    !             PREP; SOMETIMES THE BEGINNING OF THE CURRENT TALLY.
    !     KDT   = THE TALLY YEAR.

    ! Common blocks
    include 'PRGPRM.f90'

    !     DEFINE TIME AND WSBW VARIABLES FOR REGENERATION MODEL.

    ! Variables
    real    :: SQRVEC(20)
    integer :: KDT,IEVTYR,IYR,I
    data SQRVEC/1.0, .41421, .31784, .26795, .23607, .21342,&
         &.19626, .18268,.17157, .16228, .15435, .14748, .14145,&
         &.13611, .13133,.12702, .12311, .11954, .11626, .11324/

    BWB4 = 0.0
    BWAF = 0.0
    SQBWAF = 0.0
    if (NBWHST.gt.0) then
       do IYR = (IEVTYR-5),(IEVTYR-1)
          do I = 1,NBWHST
             if (IYR.ge.IBWHST(1,I).and.IYR.le.IBWHST(2,I)) then
                BWB4 = BWB4+1.0
                goto 20
             end if
             10 continue
          end do
          20 continue
       end do
       do IYR = IEVTYR,KDT
          do I = 1,NBWHST
             if (IYR.ge.IBWHST(1,I).and.IYR.le.IBWHST(2,I)) then
                BWAF = BWAF+1.0
                SQBWAF = SQBWAF+ SQRVEC(IYR-IEVTYR+1)
                goto 40
             end if
             30 continue
          end do
          40 continue
       end do
    end if
    SQREGT = SQRT(TIME)-SQBWAF
    REGT = TIME-BWAF
    return
  end subroutine ESTIME_ESTB

end module ESTIME_ESTB_MOD
