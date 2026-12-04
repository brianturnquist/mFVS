!============================!
!   Read tree damage codes   !
!============================!
! BASE $Id$
! Checked home of DAMCDS (MOD13c). Internal callers import it from this module,
! so the compiler checks its arguments; base/damcds.f90 keeps the legacy
! external procedure.
module DAMCDS_MOD
  implicit none
  private
  public :: DAMCDS

contains

  subroutine DAMCDS (II,ICODES)
    use BASDAM_MOD, only: BASDAM
    use ARRAYS_MOD, only: DAMSEV
    implicit none

    !     II    = TREE POINTER FOR LIVE TREES
    !     ICODES= DISEASE AND DAMAGE CODES ARRAY

    ! Common blocks
    include 'PRGPRM.f90'
    ! Variables
    integer :: I,II
    integer :: ICODES(6)

    !  CALL SUBROUTINE TO PROCESS DAMAGE CODES FOR BASE MODEL (SPECIAL
    !  TREE STATUS CODES, PERCENT DEFECT).

    call BASDAM (II,ICODES)

    !  STORE DAMAGE CODES FOR LATER PEST EXTENSION PROCESSING.

    do I = 1,6
       DAMSEV(I,II) = ICODES(I)
    end do

    return
  end subroutine DAMCDS

end module DAMCDS_MOD
