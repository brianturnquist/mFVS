!===============================!
!   Format two digit integers   !
!===============================!
! BASE $Id$
! Checked home of CH2NUM (MOD10a). Internal callers import it from this
! module, so the compiler checks their arguments; base/ch2num.f90 keeps the
! legacy external procedure.
module CH2NUM_MOD
  implicit none
  private
  public :: CH2NUM

contains

  subroutine CH2NUM (C2,ICYC)
    implicit none

    ! Variables
    integer :: ICYC
    character(len=2) :: C2

    !     WRITES A TWO DIGIT INTEGER INTO A CHARACTER*2 STRING.

    write (C2,20) ICYC
    20 format (I2)
    return
  end subroutine CH2NUM

end module CH2NUM_MOD
