!===============================!
!   dbsqlite : db_stack_mod
!===============================!
! Subfile names and traversal limits used by database stand input.
module DB_STACK_MOD
  implicit none
  private

  public :: ALLSUB, SUBNAM, ITOP, MAXLEN, MAXTOP

  ! Variables
  character(len=6) :: ALLSUB
  character(len=255) :: SUBNAM

  integer :: ITOP,MAXLEN,MAXTOP

  ! VARIABLE DEFINITIONS:

  !  ALLSUB --
  !    ITOP --
  !  MAXLEN --
  !  MAXTOP --
  !  SUBNAM --
end module DB_STACK_MOD
