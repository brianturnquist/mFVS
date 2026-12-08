!=======================!
!   dispatch : ccfcal   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for CCFCAL (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant table binds at selection.
! TT and UT share CCFCAL_FAMILY. The other bindings are in the variant
! defaults table.
module CCFCAL_MOD
  implicit none
  private

  public :: CCFCAL, CCFCAL_BIND

  public :: CCFCAL_IFACE

  abstract interface
    subroutine CCFCAL_IFACE(ISPC,D,H,JCR,P,LTHIN,CCFT,CRWDTH,MODE)
      implicit none
      integer :: ISPC
      real :: D
      real :: H
      integer :: JCR
      real :: P
      logical :: LTHIN
      real :: CCFT
      real :: CRWDTH
      integer :: MODE
    end subroutine CCFCAL_IFACE
  end interface

  procedure(CCFCAL_IFACE), pointer :: CCFCAL_IMPL => null()

contains

  subroutine CCFCAL_BIND(IMPL)
    procedure(CCFCAL_IFACE) :: IMPL
    CCFCAL_IMPL => IMPL
  end subroutine CCFCAL_BIND

  subroutine CCFCAL(ISPC,D,H,JCR,P,LTHIN,CCFT,CRWDTH,MODE)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: D
    real :: H
    integer :: JCR
    real :: P
    logical :: LTHIN
    real :: CCFT
    real :: CRWDTH
    integer :: MODE
    if (.not.associated(CCFCAL_IMPL)) call DISPATCH_UNBOUND('CCFCAL')
    call CCFCAL_IMPL(ISPC,D,H,JCR,P,LTHIN,CCFT,CRWDTH,MODE)
  end subroutine CCFCAL

end module CCFCAL_MOD
