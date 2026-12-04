!============================!
!   Create event variables   !
!============================!
! BASE $Id$
! Checked home of EVMKV (MOD11b). Internal callers import it from this module,
! so the compiler checks their arguments; base/evmkv.f90 keeps the legacy
! external procedure.
module EVMKV_MOD
  implicit none
  private
  public :: EVMKV

contains

  subroutine EVMKV(CTOK)
    use ERRGRO_MOD, only: ERRGRO
    use OPCOM_MOD, only: MXTST5, CTSTV5, LEVUSE, LTSTV5, ITST5
    implicit none

    !     CREATES A NEW VARIABLE, IF IT CAN!

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    character(len=*) :: CTOK

    if (ITST5.lt.MXTST5) then
       ITST5 = ITST5+1
       CTSTV5(ITST5) = CTOK
       LTSTV5(ITST5) = .false.
       LEVUSE = .true.
    else
       call ERRGRO (.true.,10)
       call ERRGRO (.true.,12)
       write (16,*) 'ISSUED IN EVMKV'
    end if
    return
  end subroutine EVMKV

end module EVMKV_MOD
