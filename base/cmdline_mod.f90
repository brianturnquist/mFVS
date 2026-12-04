!==================================================!
!   Checked command-line and restart controls       !
!==================================================!
! BASE $Id$
module CMDLINE_MOD
  use VARCFG_MOD, only: VARIANT_SELECTED, FVS_NO_VARIANT
  implicit none
  private


  public :: fvsGetStoppointCodes, fvsSetStoppointCodes, fvsGetRestartCode
  public :: clearrestartcode, fvsGetKeywordFileName, fvsSetRtnCode, fvsGetRtnCode

  !     The external adapters keep the original calling conventions.
  !     Both the Fortran and C paths use the same implementations.
contains

  subroutine fvsGetStoppointCodes (spptcd,spptyr)
    use GLBLCNTL_MOD, only: MINORSTOPPTCODE, MINORSTOPPTYEAR
    implicit none

    ! Common blocks


    ! Variables
    integer :: spptcd,spptyr
    if (.not.VARIANT_SELECTED()) then
       spptcd = -FVS_NO_VARIANT
       spptyr = -FVS_NO_VARIANT
       return
    end if

    spptcd = minorstopptcode
    spptyr = minorstopptyear
    return
  end subroutine fvsGetStoppointCodes

  subroutine fvsSetStoppointCodes (spptcd,spptyr)
    use GLBLCNTL_MOD, only: MINORSTOPPTCODE, MINORSTOPPTYEAR
    implicit none

    ! Common blocks


    ! Variables
    integer :: spptcd,spptyr
    if (.not.VARIANT_SELECTED()) return
    minorstopptcode = spptcd
    minorstopptyear = spptyr
    return
  end subroutine fvsSetStoppointCodes

  subroutine fvsGetRestartCode (restrtcd)
    use GLBLCNTL_MOD, only: FVSRTNCODE, RESTARTCODE
    implicit none

    ! Common blocks


    ! Variables
    integer :: restrtcd
    if (.not.VARIANT_SELECTED()) then
       restrtcd = -FVS_NO_VARIANT
       return
    end if

    if (fvsRtnCode == 0) then
       restrtcd = restartcode
    else
       restrtcd = 0
    end if
    return
    entry clearrestartcode
    if (.not.VARIANT_SELECTED()) return
    restartcode = 0
    return
  end subroutine fvsGetRestartCode

  subroutine fvsGetKeywordFileName (fn,mxch,nch)
    use GLBLCNTL_MOD, only: KEYWORDFILE
    implicit none

    ! Common blocks


    ! Variables
    integer :: mxch,nch
    character(mxch) :: fn

    !     nch of 251 is key to save, not load, filename
    if (.not.VARIANT_SELECTED()) then
       nch = -FVS_NO_VARIANT
       return
    end if

    if (nch == 251) then
       keywordfile = fn
       return
    else
       fn = " "
    end if

    if (mxch < 1) return

    nch = min(mxch,len_trim(keywordfile))
    if (nch > 0) fn = keywordfile(:nch)
    return
  end subroutine fvsGetKeywordFileName

  subroutine fvsSetRtnCode (rtnCode)
    use FILCLOSE_MOD, only: FILCLOSE
    use GLBLCNTL_MOD, only: FVSRTNCODE
    implicit none
    ! Common blocks
    ! Variables
    integer :: rtnCode


    if (.not.VARIANT_SELECTED()) return
    fvsRtnCode = rtnCode

    !     if in an error state, close the files.

    if (fvsRtnCode /= 0) call filclose
    return
  end subroutine fvsSetRtnCode

  subroutine fvsGetRtnCode (rtnCode)
    use GLBLCNTL_MOD, only: FVSRTNCODE
    implicit none

    ! Common blocks
    ! Variables
    integer :: rtnCode


    if (.not.VARIANT_SELECTED()) then
       rtnCode = FVS_NO_VARIANT
       return
    end if

    rtnCode = fvsRtnCode
    return
  end subroutine fvsGetRtnCode


end module CMDLINE_MOD
