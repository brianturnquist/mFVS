!============================!
!   Add debugging requests   !
!============================!
! BASE $Id$
! Checked home of DBADD (MOD13a). Internal callers import it from this module,
! so the compiler checks its arguments; base/dbadd.f90 keeps the legacy
! external procedure.
module DBADD_MOD
  implicit none
  private
  public :: DBADD

contains

  subroutine DBADD (SUBIN,NC,ICYC,IRC)
    use CH2NUM_MOD, only: CH2NUM
    use DB_STACK_MOD, only: SUBNAM, ITOP, MAXTOP
    implicit none

    ! Common blocks

    ! Variables
    integer :: IRC,ICYC,NC,IPLEN,I,IS,IE
    character(len=*) :: SUBIN

    IPLEN = ITOP+NC+4
    if (IPLEN.lt.MAXTOP) then
       do I = 1,NC
          ITOP = ITOP+1
          SUBNAM (ITOP:ITOP) = SUBIN(I:I)
          40 continue
       end do
       ITOP = ITOP+1
       SUBNAM(ITOP:ITOP) = ' '
       ITOP = ITOP+3
       SUBNAM(ITOP:ITOP) = ' '
       IS = ITOP-2
       IE = ITOP-1
       call CH2NUM (SUBNAM (IS:IE),ICYC)
       IRC = 0
    else
       IRC = 2
    end if
    return
  end subroutine DBADD

end module DBADD_MOD
