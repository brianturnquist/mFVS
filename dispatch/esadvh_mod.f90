!=======================!
!   dispatch : esadvh   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESADVH (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESADVH_AK (AK); ESADVH_CI (CI); ESADVH_EM (EM); ESADVH_IE
! (IE); ESADVH_KT (KT). ESADVH has implementations with different argument
! lists, so its name is a generic interface with one specific per argument list
! and no legacy external symbol; each variant binds only the specific its
! implementation has.
module ESADVH_MOD
  implicit none
  private

  public :: ESADVH, ESADVH_ARGS7_BIND, ESADVH_ARGS9_BIND

  abstract interface
    subroutine ESADVH_ARGS7_IFACE(I,HHT,DELAY,GENTIM,TRAGE,JOSTND,DEBUG)
      implicit none
      integer :: I
      real :: HHT
      real :: DELAY
      real :: GENTIM
      real :: TRAGE
      integer :: JOSTND
      logical :: DEBUG
    end subroutine ESADVH_ARGS7_IFACE
    subroutine ESADVH_ARGS9_IFACE(EMSQR,I,HHT,DELAY,ELEV,DILATE,IHTSER,GENTIM,TRAGE)
      implicit none
      real :: EMSQR
      integer :: I
      real :: HHT
      real :: DELAY
      real :: ELEV
      real :: DILATE
      integer :: IHTSER
      real :: GENTIM
      real :: TRAGE
    end subroutine ESADVH_ARGS9_IFACE
  end interface

  procedure(ESADVH_ARGS7_IFACE), pointer :: ESADVH_ARGS7_IMPL => null()
  procedure(ESADVH_ARGS9_IFACE), pointer :: ESADVH_ARGS9_IMPL => null()

  interface ESADVH
    module procedure ESADVH_ARGS7
    module procedure ESADVH_ARGS9
  end interface

contains

  subroutine ESADVH_ARGS7_BIND(IMPL)
    procedure(ESADVH_ARGS7_IFACE) :: IMPL
    ESADVH_ARGS7_IMPL => IMPL
  end subroutine ESADVH_ARGS7_BIND

  subroutine ESADVH_ARGS7(I,HHT,DELAY,GENTIM,TRAGE,JOSTND,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: I
    real :: HHT
    real :: DELAY
    real :: GENTIM
    real :: TRAGE
    integer :: JOSTND
    logical :: DEBUG
    if (.not.associated(ESADVH_ARGS7_IMPL)) call DISPATCH_UNBOUND('ESADVH')
    call ESADVH_ARGS7_IMPL(I,HHT,DELAY,GENTIM,TRAGE,JOSTND,DEBUG)
  end subroutine ESADVH_ARGS7

  subroutine ESADVH_ARGS9_BIND(IMPL)
    procedure(ESADVH_ARGS9_IFACE) :: IMPL
    ESADVH_ARGS9_IMPL => IMPL
  end subroutine ESADVH_ARGS9_BIND

  subroutine ESADVH_ARGS9(EMSQR,I,HHT,DELAY,ELEV,DILATE,IHTSER,GENTIM,TRAGE)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: EMSQR
    integer :: I
    real :: HHT
    real :: DELAY
    real :: ELEV
    real :: DILATE
    integer :: IHTSER
    real :: GENTIM
    real :: TRAGE
    if (.not.associated(ESADVH_ARGS9_IMPL)) call DISPATCH_UNBOUND('ESADVH')
    call ESADVH_ARGS9_IMPL(EMSQR,I,HHT,DELAY,ELEV,DILATE,IHTSER,GENTIM,TRAGE)
  end subroutine ESADVH_ARGS9

end module ESADVH_MOD
