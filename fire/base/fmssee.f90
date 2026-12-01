!========================!
!   fire/base : fmssee   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMSSEE_MOD's FMSSEE (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSSEE(IT,JSP,D,H,SNUM,ITYP,DEBUG,IOUT)
  use FMSSEE_MOD, only: FMSSEE_CHECKED => FMSSEE
  implicit none
  integer :: IT
  integer :: JSP
  real :: D
  real :: H
  real :: SNUM
  integer :: ITYP
  logical :: DEBUG
  integer :: IOUT
  call FMSSEE_CHECKED(IT,JSP,D,H,SNUM,ITYP,DEBUG,IOUT)
  return
end subroutine FMSSEE
