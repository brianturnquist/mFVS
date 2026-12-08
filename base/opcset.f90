!===================================!
!   Sort activities within cycles   !
!===================================!
! BASE $Id$
! Checked home of OPCSET (MOD13b). Internal callers import it from this module,
! so the compiler checks its arguments; base/opcset.f90 keeps the legacy
! external procedure.
module OPCSET_MOD
  implicit none
  private
  public :: OPCSET

contains

  subroutine OPCSET (ICYC)
    use IAPSRT_MOD, only: IAPSRT
    use OPCOM_MOD, only: IMG1, IMG2, IACT, IMGPTS, IOPCYC, IOPSRT
    implicit none

    !     OPTION PROCESSING ROUTINE - NL CROOKSTON - JAN 1981 - MOSCOW

    !     SETS UP IOPCYC AS AN WITHIN CYCLE SORT INTO ASSENDING ORDER
    !     OF ACTIVITY NUMBER.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: ICYC,I

    !     IF IMG1 IS ZERO (THERE ARE NO ACTIVITIES FOR THE CYCLE);
    !     THEN: RETURN

    IMG1 = IMGPTS(ICYC,1)
    if (IMG1 .eq. 0) return
    IMG2 = IMGPTS(ICYC,2)

    !     COPY THIS CYCLE'S PORTION OF THE ALL CYCLE SORT ARRAY INTO
    !     THE WITHIN CYCLE SORT ARRAY

    do I = IMG1,IMG2
       IOPCYC(I) = IOPSRT(I)
       10 continue
    end do

    !     SORT IOPCYC ON ASSENDING ACTIVITY NUMBERS.

    call IAPSRT(IMG2-IMG1+1,IACT,IOPCYC(IMG1),.false.)
    return
  end subroutine OPCSET

end module OPCSET_MOD
