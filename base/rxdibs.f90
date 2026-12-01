!===================================!
!   Compute inside bark diameters   !
!===================================!
! BASE $Id$
! External compatibility wrapper for RXDIBS_MOD's RXDIBS (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine RXDIBS(DBH,FC,HT,TOPD,SMDIA,GLOGLN,NUMLOG,JOSTND)
  use RXDIBS_MOD, only: RXDIBS_CHECKED => RXDIBS
  implicit none
  real :: DBH
  real :: FC
  real :: HT
  real :: TOPD
  real :: SMDIA(20)
  real :: GLOGLN(20)
  integer :: NUMLOG
  integer :: JOSTND
  call RXDIBS_CHECKED(DBH,FC,HT,TOPD,SMDIA,GLOGLN,NUMLOG,JOSTND)
  return
end subroutine RXDIBS
