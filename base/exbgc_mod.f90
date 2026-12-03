!=============================================!
!   Provide biogeochemistry extension stubs   !
!=============================================!
! BASE $Id$
! Checked home of EXBGC, BGCINT, BGCIN, BGCGO, BGCGRO, BGCFVS (MOD14). Internal
! callers import them from this module, so the compiler checks their arguments;
! base/exbgc.f90 keeps the legacy external procedures.
module EXBGC_MOD
  implicit none
  private
  public :: EXBGC, BGCINT, BGCIN, BGCGO, BGCGRO, BGCFVS

contains

  subroutine EXBGC
    use ERRGRO_MOD, only: ERRGRO
    implicit none

    !     EXTERNAL REFERENCES FOR THE BGC MODEL (KELSEY MILNER)

    ! Variables
    integer :: I1,I2
    real    :: ARRAY(12)
    logical :: LNOTBK(12),L,LKECHO
    character(len=8) :: KEYWRD
    integer :: IDANUW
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

    ! BGCGO CALLED FROM GRINCR

    entry BGCGO(L)
    L = .false.
    return

    ! BGCGRO CALLED FROM GRINCR

    entry BGCGRO(I1,I2)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = I1
    IDANUW = I2

    return

    ! BGCFVS CALLED FROM GRADD

    entry BGCFVS(I1)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = I1

    return

  end subroutine EXBGC

end module EXBGC_MOD
