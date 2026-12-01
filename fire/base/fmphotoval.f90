!============================!
!   fire/base : fmphotoval   !
!============================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMPHOTOVAL_MOD's FMPHOTOVAL (SP11 +
! MOD14). It keeps the legacy external symbol and argument types for any caller
! not using the module.
subroutine FMPHOTOVAL(FOTOREF,FOTOCODE,FOTOVAL,FOTOVALS)
  use FMPHOTOVAL_MOD, only: FMPHOTOVAL_CHECKED => FMPHOTOVAL
  implicit none
  include 'FMPARM.f90'
  integer :: FOTOREF
  integer :: FOTOCODE
  real :: FOTOVAL(MXFLCL)
  real :: FOTOVALS(9)
  call FMPHOTOVAL_CHECKED(FOTOREF,FOTOCODE,FOTOVAL,FOTOVALS)
  return
end subroutine FMPHOTOVAL
