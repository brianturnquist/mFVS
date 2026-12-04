!========================!
!   base : twigcom_mod
!========================!
! Basal area in larger diameter classes (EBAU).
module TWIGCOM_MOD
  implicit none
  private

  public :: EBAU

  ! Variables
  real    :: EBAU(50)

  !  VARIABLE DEFINITIONS:

  !    EBAU = ARRAY CONTAINING TOTAL BASAL AREA IN DIAMETER CLASSES
  !           GREATER THAN OR EQUAL TO THE DIAMETER CLASS OF THE
  !           SUBJECT TREE.
end module TWIGCOM_MOD
