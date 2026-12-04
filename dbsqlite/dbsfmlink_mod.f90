!==========================!
!   dbsqlite : dbsfmlink   !
!==========================!
! DBSQLITE $Id$
! Checked home of DBSFMLINK (MOD11e). Internal callers import it from this
! module, so the compiler checks their arguments; dbsqlite/dbsfmlink.f90 keeps
! the legacy external procedure.
module DBSFMLINK_MOD
  implicit none
  private
  public :: DBSFMLINK

contains

  subroutine DBSFMLINK(I)
    use DB_STATE_MOD, only: ICANPR
    implicit none

    !     PURPOSE: TO PASS SOME INFORMATION FROM FFE TO THE DATABASE
    !              EXTENSION, WITHOUT INCLUDING DBSCOM.F77 IN FFE SUBROUTINES.
    !              THIS SEEMS NECESSARY IN ORDER TO COMPILE FFE FOR BOTH PC AND UNIX.
    !     AUTH: S. REBAIN -- FMSC -- JUNE 2006

    ! Common blocks

    ! Variables
    integer :: I

    ICANPR = I

  end subroutine DBSFMLINK

end module DBSFMLINK_MOD
