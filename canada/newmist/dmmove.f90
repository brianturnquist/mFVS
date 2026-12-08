!===============================!
!   canada/newmist : dmmove     !
!===============================!
! Keeps the infections of BC's spatial mistletoe model with their trees when
! tree records are copied or exchanged (bug 139). MISPUT moves the ratings.
module DMMOVE_MOD
  implicit none
  private
  public :: DMCMPR, DMCOPY, DMSWAP

contains

  !     COPY THE INFECTIONS OF RECORD IFROM TO RECORD ITO.

  subroutine DMCOPY (IFROM,ITO)
    use DMCOM_MOD, only: BRKPNT, PBRKPT, NEWSPR, NEWINT, DMINF, DMINF_BC
    integer, intent(in) :: IFROM,ITO

    if (.not.DMUSED()) return
    BRKPNT(ITO,:) = BRKPNT(IFROM,:)
    PBRKPT(ITO,:) = PBRKPT(IFROM,:)
    NEWSPR(ITO,:) = NEWSPR(IFROM,:)
    NEWINT(ITO,:) = NEWINT(IFROM,:)
    DMINF(ITO,:,:) = DMINF(IFROM,:,:)
    DMINF_BC(ITO,:,:,:) = DMINF_BC(IFROM,:,:,:)
  end subroutine DMCOPY

  !     GIVE COMPRESSED RECORD ITO THE INFECTIONS OF RECORD IFROM. ITS HEIGHT IS
  !     AN AVERAGE, SO DMNTRD MUST NOT MAP THEM FROM IFROM'S OLD CROWN.

  subroutine DMCMPR (IFROM,ITO)
    use DMCOM_MOD, only: PBRKPT
    integer, intent(in) :: IFROM,ITO

    if (.not.DMUSED()) return
    call DMCOPY (IFROM,ITO)
    PBRKPT(ITO,:) = 0.0
  end subroutine DMCMPR

  !     EXCHANGE THE INFECTIONS OF TWO RECORDS.

  subroutine DMSWAP (IREC1,IREC2)
    use DMCOM_MOD, only: CRTHRD, BPCNT, ACTIVE, DEAD_BC, MAXBC, BRKPNT, PBRKPT, NEWSPR, &
         &NEWINT, DMINF, DMINF_BC
    integer, intent(in) :: IREC1,IREC2
    integer :: I,J,K

    if (.not.DMUSED()) return
    do I = 1,BPCNT
       call SWAP (BRKPNT(IREC1,I),BRKPNT(IREC2,I))
       call SWAP (PBRKPT(IREC1,I),PBRKPT(IREC2,I))
    end do
    do I = 1,CRTHRD
       call SWAP (NEWSPR(IREC1,I),NEWSPR(IREC2,I))
       call SWAP (NEWINT(IREC1,I),NEWINT(IREC2,I))
       do J = 1,DEAD_BC
          call SWAP (DMINF(IREC1,I,J),DMINF(IREC2,I,J))
       end do
       do K = 1,MAXBC
          do J = 1,ACTIVE
             call SWAP (DMINF_BC(IREC1,I,J,K),DMINF_BC(IREC2,I,J,K))
          end do
       end do
    end do
  end subroutine DMSWAP

  !     NEWMOD CAN KEEP ITS VALUE FROM A BC STAND AFTER ANOTHER VARIANT IS
  !     SELECTED, SO TEST THE VARIANT TOO.

  logical function DMUSED ()
    use DMCOM_MOD, only: NEWMOD
    use VARCFG_MOD, only: CFG_VARIANTCD
    DMUSED = NEWMOD .and. CFG_VARIANTCD.eq.'BC'
  end function DMUSED

  subroutine SWAP (A,B)
    real, intent(inout) :: A,B
    real :: X
    X = A
    A = B
    B = X
  end subroutine SWAP

end module DMMOVE_MOD
