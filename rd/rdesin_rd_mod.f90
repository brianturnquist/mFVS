!=================!
!   rd : rdesin   !
!=================!
! RD $Id$
! BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS implementation of
! RDESIN (SP08 + MOD14), renamed RDESIN_RD. Each of these variants' BINDIMPL
! routine binds it to the dispatcher in dispatch/exrd_mod.f90 when the program
! is loaded; callers use the dispatcher. The bodies are unchanged.
module RDESIN_RD_MOD
  implicit none
  private
  public :: RDESIN_RD

contains

  subroutine RDESIN_RD
    use ESHAP_MOD, only: MINREP
    implicit none

    !  THIS SUBROUTINE HAS ONE FUNCTION: TO CHANGE THE VALUE OF
    !  MINREP FROM 50 TO 30 WHEN THE ROOT DISEASE MODEL IS
    !  BEING USED. THIS SUBROUTINE IS BEING CALLED FROM INITRE
    !  AFTER THE CALL TO ESINIT BUT BEFORE THE CALL TO THE ESTAB
    !  KEYWORD PROCESSOR. THUS, THE FOLLOWING CONDITIONS WILL EXIST
    !  DEPENDING ON USER-SPECIFIED OPTIONS.
    !  1) IF ROOT DISEASE IS NOT ACTIVE MINREP WILL BE THE DEFAULT OF
    !     50 UNLESS THE MINREP KEYWORD IS SPECIFIED.
    !  2) IF ROOT DISEASE IS ACTIVE MINREP WILL HAVE THE VALUE OF 30
    !     UNLESS THE MINREP KEYWORD IS SPECIFIED.

    !  CALLED BY :
    !     INITRE  [PROGNOSIS]

    !  CALLS     :
    !     NONE

    !  Revision History :
    !   08/24/89 - Last revision date.
    !   08/28/14 Lance R. David (FMSC)
    !     Added implicit none and declared variables.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'PLOT.f90'

    MINREP = 30

    return
  end subroutine RDESIN_RD

end module RDESIN_RD_MOD
