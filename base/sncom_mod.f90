!======================!
!   base : sncom_mod
!======================!
! Forest and district codes (former SECOM).
module SNCOM_MOD
  implicit none
  private

  public :: ISEFOR, KODIST

  !  COMMON BLOCK FOR ALL VARIABLES UNIQUE TO SN VARIANT.

  ! Variables
  integer :: ISEFOR,KODIST

  !  VARIABLE DEFINITIONS:
  !     ISEFOR= FOREST CODE FROM FORKOD.  DOES NOT INCLUDE DISTRICT.
  !     KODIST= DISTRICT NUMBER

  !--END COMMON
end module SNCOM_MOD
