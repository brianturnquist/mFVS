!=============================================!
!   Provide biogeochemistry extension stubs   !
!=============================================!
! BASE $Id$
! Checked home of EXBGC, BGCINT and BGCIN (MOD14). Callers import them from this
! module, so the compiler checks their arguments.
module EXBGC_MOD
  implicit none
  private
  public :: EXBGC, BGCINT, BGCIN

contains

  subroutine EXBGC
    use ERRGRO_MOD, only: ERRGRO
    implicit none

    !     EXTERNAL REFERENCES FOR THE BGC MODEL (KELSEY MILNER)

    ! Variables
    real    :: ARRAY(12)
    logical :: LNOTBK(12),LKECHO
    character(len=8) :: KEYWRD
    real    :: RDANUW
    character(len=8) :: CDANUW
    logical :: LDANUW

    ! BGCINT CALLED FROM INITRE

    entry BGCINT
    return

    ! BGCIN CALLED FROM INITRE

    entry BGCIN(KEYWRD,ARRAY,LNOTBK,LKECHO)

    call ERRGRO (.true.,11)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = ARRAY(1)
    CDANUW(1:8) = KEYWRD(1:8)
    LDANUW = LKECHO
    LDANUW = LNOTBK(1)

    return

  end subroutine EXBGC

end module EXBGC_MOD
