!=======================!
!   dispatch : pvref1   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for PVREF1 (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: PVREF1_EM (EM); PVREF1_IE (IE); PVREF1_KT (KT). PVREF1 has
! implementations with different argument lists, so its name is a generic
! interface with one specific per argument list and no legacy external symbol;
! each variant binds only the specific its implementation has.
module PVREF1_MOD
  implicit none
  private

  public :: PVREF1, PVREF1_ARGS3_BIND, PVREF1_ARGS6_BIND

  abstract interface
    subroutine PVREF1_ARGS3_IFACE(KARD2,LPVCOD,LPVREF)
      implicit none
      character(len=10) :: KARD2
      logical :: LPVCOD
      logical :: LPVREF
    end subroutine PVREF1_ARGS3_IFACE
    subroutine PVREF1_ARGS6_IFACE(KARD2,ARRAY2,I1,I2,LPVCOD,LPVREF)
      implicit none
      character(len=10) :: KARD2
      real :: ARRAY2
      integer :: I1
      integer :: I2
      logical :: LPVCOD
      logical :: LPVREF
    end subroutine PVREF1_ARGS6_IFACE
  end interface

  procedure(PVREF1_ARGS3_IFACE), pointer :: PVREF1_ARGS3_IMPL => null()
  procedure(PVREF1_ARGS6_IFACE), pointer :: PVREF1_ARGS6_IMPL => null()

  interface PVREF1
    module procedure PVREF1_ARGS3
    module procedure PVREF1_ARGS6
  end interface

contains

  subroutine PVREF1_ARGS3_BIND(IMPL)
    procedure(PVREF1_ARGS3_IFACE) :: IMPL
    PVREF1_ARGS3_IMPL => IMPL
  end subroutine PVREF1_ARGS3_BIND

  subroutine PVREF1_ARGS3(KARD2,LPVCOD,LPVREF)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=10) :: KARD2
    logical :: LPVCOD
    logical :: LPVREF
    if (.not.associated(PVREF1_ARGS3_IMPL)) call DISPATCH_UNBOUND('PVREF1')
    call PVREF1_ARGS3_IMPL(KARD2,LPVCOD,LPVREF)
  end subroutine PVREF1_ARGS3

  subroutine PVREF1_ARGS6_BIND(IMPL)
    procedure(PVREF1_ARGS6_IFACE) :: IMPL
    PVREF1_ARGS6_IMPL => IMPL
  end subroutine PVREF1_ARGS6_BIND

  subroutine PVREF1_ARGS6(KARD2,ARRAY2,I1,I2,LPVCOD,LPVREF)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=10) :: KARD2
    real :: ARRAY2
    integer :: I1
    integer :: I2
    logical :: LPVCOD
    logical :: LPVREF
    if (.not.associated(PVREF1_ARGS6_IMPL)) call DISPATCH_UNBOUND('PVREF1')
    call PVREF1_ARGS6_IMPL(KARD2,ARRAY2,I1,I2,LPVCOD,LPVREF)
  end subroutine PVREF1_ARGS6

end module PVREF1_MOD
