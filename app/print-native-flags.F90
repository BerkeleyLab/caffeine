program print_native_flags
  use iso_fortran_env, only: COMPILER_VERSION, COMPILER_OPTIONS, error_unit
  implicit none

  character(:), allocatable :: flags
  logical :: stand_alone

#if VERBOSE
  logical, parameter :: verbose = .true.
#else
  logical, parameter :: verbose = .false.
#endif
  if (verbose) then
    write(error_unit,'(A,A)') "COMPILER_VERSION=", COMPILER_VERSION()
    write(error_unit,'(A,A)') "COMPILER_OPTIONS=", COMPILER_OPTIONS()
  end if

  stand_alone = COMMAND_ARGUMENT_COUNT() > 0

  call write_flags

contains
subroutine write_flags
#if __flang__
# if __flang_major__ <= 21
   ! no multi-image support before 22
# else
   call set("-fcoarray")

   call no("IMAGE_QUERY")
   call no("CHANGE_TEAM_ASSOC")
#  if __flang_major__ == 22
     call no("COARRAY")

     ! issue #205953
     call no("NUM_IMAGES_TEAM")
     call no("THIS_IMAGE_TEAM")
     call no("TEAM_NUMBER_TEAM")

     call set("-DIGNORE_FAILURES=2") ! type checks for team
#  elif __flang_major__ == 23
     call no("COARRAY_INIT")
     call no("COARRAY_LOCAL_ACCESS")
     call no("PUTGET")

     call no("EVENT")
     call no("LOCK")
     call no("NOTIFY")
#  elif __flang_major__ >= 24
     call no("MODULE_COARRAY_INIT")
     call no("PUTGET")

     call no("LOCK")
     call no("NOTIFY")
#  endif
# endif
#elif __LFORTRAN__
#  if   __LFORTRAN_MAJOR__ == 0 && __LFORTRAN_MINOR__ <= 63
   ! no multi-image support before 0.64.0
#  else
     call set("--coarray=true")
     call set("--realloc-lhs-arrays")
     call no("IMAGE_QUERY")
     call no("CHANGE_TEAM_ASSOC")
     call no("PUTGET_INTRINSIC_ARRAY_CONTIG")
     call no("PUTGET_INTRINSIC_ARRAY_STRIDED")
     call no("EVENT")
     call no("LOCK")
     call no("NOTIFY")
#    if  __LFORTRAN_MAJOR__ == 0 && __LFORTRAN_MINOR__ == 64
     call no("TEAM")

     call no("CO_BROADCAST_DERIVED_POD")

     call no("ALLOC_COARRAY")
     call no("COARRAY_QUERY")
#    elif  __LFORTRAN_MAJOR__ == 0 && __LFORTRAN_MINOR__ == 65
     call no("GET_TEAM")
     call no("NUM_IMAGES_TEAM")
     call no("THIS_IMAGE_TEAM")
     call no("TEAM_NUMBER")

     call no("CO_BROADCAST_DERIVED_POD")

     call no("ALLOC_COARRAY_CLEANUP")
     call no("IMAGE_INDEX")
     call no("THIS_IMAGE_COARRAY")
#    elif  __LFORTRAN_MAJOR__ == 0 && (__LFORTRAN_MINOR__ >= 66 && __LFORTRAN_MINOR__ <= 69)
     call no("GET_TEAM")
     call no("NUM_IMAGES_TEAM")
     call no("THIS_IMAGE_TEAM")
     call no("TEAM_NUMBER")

     call no("ALLOC_COARRAY_CLEANUP")
     call no("IMAGE_INDEX")
     call no("THIS_IMAGE_COARRAY")
#    elif  __LFORTRAN_MAJOR__ == 0 && __LFORTRAN_MINOR__ == 70 && __LFORTRAN_PATCHLEVEL__ == 0
     ! LFortran release 0.70.0
     call no("TEAM_NUMBER")

     call no("ALLOC_COARRAY_CLEANUP")
     call no("IMAGE_INDEX")
#    else
   if (INDEX(COMPILER_VERSION(), '-g') == 0) then 
     ! LFortran release 0.70.1 .. 0.71
   else 
     ! LFortran git snapshot or newer, assume latest we know about
     call yes("PUTGET_INTRINSIC_ARRAY_CONTIG")
     call yes("PUTGET_INTRINSIC_ARRAY_STRIDED")
     call yes("CHANGE_TEAM_ASSOC")
     call yes("EVENT")
     call yes("NOTIFY")
      call no("NOTIFY_ARRAY_CONTIG")
      call no("NOTIFY_ARRAY_STRIDED")
     call yes("LOCK_TYPE")
   end if
#  endif
#  endif
#elif NAGFOR
   if (.not. stand_alone) return
#  if __NAG_COMPILER_RELEASE >= 72
     ! __NAG_COMPILER_BUILD contains build number
     !call set("-coarray=cosmp")     ! set in Makefile
     call set("-DTYPES_PRIF_COMPLIANT=0")

     call no("FAILED_IMAGES_TEAM")  ! missing F2018 feature
     call no("STOPPED_IMAGES_TEAM") ! missing F2018 feature
     call no("IMAGE_STATUS_TEAM")   ! missing F2018 feature

     call no("NOTIFY") ! missing F2023 feature
#  endif
#elif __GFORTRAN__
   if (.not. stand_alone) return
#  if __GNUC__ >= 16
     !call set("-fcoarray=lib")   ! set in Makefile
     call set("-DTYPES_PRIF_COMPLIANT=0")

     call no("NOTIFY") ! missing F2023 feature
     call no("IMAGE_INDEX_TEAM_NUMBER") ! https://gcc.gnu.org/bugzilla/show_bug.cgi?id=126777
     call no("NUM_IMAGES_TEAM")         ! https://gcc.gnu.org/bugzilla/show_bug.cgi?id=126781 
     call no("CO_MIN") ! https://gcc.gnu.org/bugzilla/show_bug.cgi?id=126776
     call no("CO_MAX") ! CO_MIN/CO_MAX(character) runtime crash
     call no("CHANGE_TEAM_ASSOC") ! runtime crash
#  endif
#elif _CRAYFTN
   if (.not. stand_alone) return
   ! More details in _RELEASE_MINOR, _RELEASE_PATCHLEVEL, _RELEASE_STRING
#  if _RELEASE_MAJOR >= 18
     !call set("-hcaf")   ! set in Makefile
#    if _RELEASE_MAJOR < 19
       call no("NOTIFY") ! missing F2023 feature
#    endif
     call set("-DTYPES_PRIF_COMPLIANT=0")
     call no("COSHAPE") ! missing F2018 feature
     call no("CO_BROADCAST_DERIVED_POD") ! fails to broadcast the entire array of derived type
     call set("-DIGNORE_FAILURES=2") ! CO_MIN(character) get wrong answer with > 9 images
#  endif
#elif __INTEL_COMPILER
   if (.not. stand_alone) return
#  if __INTEL_COMPILER >= 20250302
     !call set("-coarray")   ! set in Makefile
     call set("-DTYPES_PRIF_COMPLIANT=0")

     call no("NOTIFY") ! missing F2023 feature
     call no("TEAM_TYPE") ! avoid runtime errors from CHECK_TYPE_COMPLIANCE
     call set("-DIGNORE_FAILURES=4") ! CO_MIN/CO_MAX(character) get the wrong answer at runtime (no change)
#  endif
#endif

  if (allocated(flags)) write(*,'(A)') flags
end subroutine
subroutine yes(flag)
  character(*), intent(in) :: flag
  call define(flag, .true.)
end subroutine
subroutine no(flag)
  character(*), intent(in) :: flag
  call define(flag, .false.)
end subroutine
subroutine define(flag,val)
  character(*), intent(in) :: flag
  logical, intent(in) :: val
  character(:), allocatable :: tmp
  if (INDEX(flag,"HAVE") > 0 .or. INDEX(flag,"-D") > 0) error stop flag
  allocate(character(0) :: tmp)
  tmp = "-DHAVE_"
  tmp = tmp // flag
  if (.not. val) tmp = tmp // "=0"
  call set(tmp)
end subroutine
subroutine set(flag)
  character(*), intent(in) :: flag
  if (.not. allocated(flags)) then
    allocate(character(0) :: flags)
    flags = "-DHAVE_MULTI_IMAGE"
  end if
  flags = flags // " " // flag
end subroutine

end program
