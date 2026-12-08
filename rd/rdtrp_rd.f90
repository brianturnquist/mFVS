!================!
!   rd : rdtrp   !
!================!
! RD $Id$
! BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS implementation of
! RDTRP (SP08 + MOD14), renamed RDTRP_RD. Each of these variants' BINDIMPL
! routine binds it to the dispatcher in dispatch/exrd_mod.f90 when the program
! is loaded; callers use the dispatcher. The bodies are unchanged.
module RDTRP_RD_MOD
  implicit none
  private
  public :: RDTRP_RD

contains

  subroutine RDTRP_RD (LTRP)
    use EXRD_MOD, only: RDATV
    use CONTRL_MOD, only: NOTRIP, ICL4, ICYC, ITRN
    implicit none

    !  SUBROUTINE WHICH RETURNS LTRP TO INDICATE WHETHER TRIPLING WILL
    !  OCCUR IN THE CONTEXT OF THE ROOT DISEASE MODEL.  IF TRIPLING WILL
    !  RESULT IN MORE THAN IRRTRE TREE RECORDS BEING CREATED THEN
    !  TRIPLING IS SUPPRESSED.

    !  CALLED BY :
    !     GRINCR  [PROGNOSIS]

    !  CALLS     :
    !     RDATV   (SUBROUTINE)   [ROOT DISEASE]

    !  PARAMETERS :
    !     LTRP   -

    !  Revision History:
    !   11/06/89 - Last revision date.
    !   09/04/14 Lance R. David (FMSC)
    !     Added implicit none and declared variables.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'RDPARM.f90'

    ! Variables
    logical :: LTRP,LGO,LTEE
    integer :: ILIM

    call RDATV (LGO,LTEE)
    if (LGO) then
       ILIM = IRRTRE / 3
       LTRP = (ICYC .le. ICL4.and. ITRN .le. ILIM .and..not. NOTRIP)
    end if

    return
  end subroutine RDTRP_RD

end module RDTRP_RD_MOD
