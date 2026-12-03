!====================!
!   vbase : sdical   !
!====================!
! VBASE $Id$
! External compatibility wrappers for SDICAL_MOD's SDICAL, SDICLS, CCCLS,
! RDCLS, RDCLS2, RDSLTR and SILFTY (MOD13c). They keep the legacy external
! symbols and argument types for API clients and any caller not yet using the
! module.

subroutine SDICAL(IWHO,XMAX)
  use SDICAL_MOD, only: SDICAL_CHECKED => SDICAL
  implicit none
  integer :: IWHO
  real :: XMAX
  call SDICAL_CHECKED(IWHO,XMAX)
  return
end subroutine SDICAL

subroutine SDICLS(JSPEC,DLO,DHI,IWHO,SDIC,SDIC2,A,B,JPNUM)
  use SDICAL_MOD, only: SDICLS_CHECKED => SDICLS
  implicit none
  integer :: JSPEC
  real :: DLO
  real :: DHI
  integer :: IWHO
  real :: SDIC
  real :: SDIC2
  real :: A
  real :: B
  integer :: JPNUM
  call SDICLS_CHECKED(JSPEC,DLO,DHI,IWHO,SDIC,SDIC2,A,B,JPNUM)
  return
end subroutine SDICLS

subroutine CCCLS(JSPEC,DLO,DHI,IWHO,CRA,JPNUM)
  use SDICAL_MOD, only: CCCLS_CHECKED => CCCLS
  implicit none
  integer :: JSPEC
  real :: DLO
  real :: DHI
  integer :: IWHO
  real :: CRA
  integer :: JPNUM
  call CCCLS_CHECKED(JSPEC,DLO,DHI,IWHO,CRA,JPNUM)
  return
end subroutine CCCLS

subroutine RDCLS(JSPEC,DLO,DHI,IWHO,CLSD2,CLSTPA,CRD,JPNUM,TPAFAC,DIAMFAC)
  use SDICAL_MOD, only: RDCLS_CHECKED => RDCLS
  implicit none
  integer :: JSPEC
  real :: DLO
  real :: DHI
  integer :: IWHO
  real :: CLSD2
  real :: CLSTPA
  real :: CRD
  integer :: JPNUM
  real :: TPAFAC
  real :: DIAMFAC
  call RDCLS_CHECKED(JSPEC,DLO,DHI,IWHO,CLSD2,CLSTPA,CRD,JPNUM,TPAFAC,DIAMFAC)
  return
end subroutine RDCLS

subroutine RDCLS2(JSPEC,DLO,DHI,IWHO,CRD,JPNUM)
  use SDICAL_MOD, only: RDCLS2_CHECKED => RDCLS2
  implicit none
  integer :: JSPEC
  real :: DLO
  real :: DHI
  integer :: IWHO
  real :: CRD
  integer :: JPNUM
  call RDCLS2_CHECKED(JSPEC,DLO,DHI,IWHO,CRD,JPNUM)
  return
end subroutine RDCLS2

subroutine RDSLTR(JSPEC,IT,TREERD)
  use SDICAL_MOD, only: RDSLTR_CHECKED => RDSLTR
  implicit none
  integer :: JSPEC
  integer :: IT
  real :: TREERD
  call RDSLTR_CHECKED(JSPEC,IT,TREERD)
  return
end subroutine RDSLTR

subroutine SILFTY()
  use SDICAL_MOD, only: SILFTY_CHECKED => SILFTY
  implicit none
  call SILFTY_CHECKED()
  return
end subroutine SILFTY
