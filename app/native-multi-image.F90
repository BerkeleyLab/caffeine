! This multi-image Fortran program just exercises basic calls into each of the
! native multi-image features from the Fortran level.
! This test requires a compiler with multi-image features (possibly via Caffeine).
! This program is NOT designed to evaluate runtime correctness, just to exercise
! some basic calls to the features.

#if HAVE_MULTI_IMAGE
! feature control:
#ifndef HAVE_SYNC
#define HAVE_SYNC 1
#endif
#ifndef HAVE_SYNC_ALL
#define HAVE_SYNC_ALL HAVE_SYNC
#endif
#ifndef HAVE_SYNC_MEMORY
#define HAVE_SYNC_MEMORY HAVE_SYNC
#endif
#ifndef HAVE_SYNC_IMAGES
#define HAVE_SYNC_IMAGES HAVE_SYNC
#endif

#ifndef HAVE_IMAGE_QUERY
#define HAVE_IMAGE_QUERY 1
#endif
! We silently assume/require support for NUM_IMAGES and THIS_IMAGE with no arguments
#ifndef HAVE_THIS_IMAGE_TEAM
#define HAVE_THIS_IMAGE_TEAM HAVE_TEAM
#endif
#ifndef HAVE_NUM_IMAGES_TEAM
#define HAVE_NUM_IMAGES_TEAM HAVE_TEAM
#endif
#ifndef HAVE_IMAGE_STATUS
#define HAVE_IMAGE_STATUS HAVE_IMAGE_QUERY
#endif
#ifndef HAVE_IMAGE_STATUS_TEAM
#define HAVE_IMAGE_STATUS_TEAM ( HAVE_IMAGE_STATUS && HAVE_TEAM )
#endif
#ifndef HAVE_FAILED_IMAGES
#define HAVE_FAILED_IMAGES HAVE_IMAGE_QUERY
#endif
#ifndef HAVE_FAILED_IMAGES_TEAM
#define HAVE_FAILED_IMAGES_TEAM ( HAVE_FAILED_IMAGES && HAVE_TEAM )
#endif
#ifndef HAVE_STOPPED_IMAGES
#define HAVE_STOPPED_IMAGES HAVE_IMAGE_QUERY
#endif
#ifndef HAVE_STOPPED_IMAGES_TEAM
#define HAVE_STOPPED_IMAGES_TEAM ( HAVE_STOPPED_IMAGES && HAVE_TEAM )
#endif

#ifndef HAVE_COLLECTIVES
#define HAVE_COLLECTIVES 1
#endif
#ifndef HAVE_CO_SUM
#define HAVE_CO_SUM HAVE_COLLECTIVES
#endif
#ifndef HAVE_CO_MIN
#define HAVE_CO_MIN HAVE_COLLECTIVES
#endif
#ifndef HAVE_CO_MAX
#define HAVE_CO_MAX HAVE_COLLECTIVES
#endif
#ifndef HAVE_CO_BROADCAST
#define HAVE_CO_BROADCAST HAVE_COLLECTIVES
#endif
#ifndef HAVE_CO_BROADCAST_DERIVED_POD
#define HAVE_CO_BROADCAST_DERIVED_POD HAVE_CO_BROADCAST
#endif

! TYPES_PRIF_COMPLIANT: ISO_FORTRAN_ENV multi-image types satisfy PRIF requirements
! TYPES_IMPORT_PRIF: compiler imports the real PRIF definition of ISO_FORTRAN_ENV types
#ifndef TYPES_PRIF_COMPLIANT
#define TYPES_PRIF_COMPLIANT 1
#endif
#ifndef TYPES_IMPORT_PRIF
#define TYPES_IMPORT_PRIF 0
#endif

#ifndef HAVE_TEAM
#define HAVE_TEAM 1
#endif
#ifndef HAVE_TEAM_TYPE
#define HAVE_TEAM_TYPE HAVE_TEAM
#endif
#ifndef HAVE_GET_TEAM
#define HAVE_GET_TEAM HAVE_TEAM
#endif
#ifndef HAVE_TEAM_NUMBER
#define HAVE_TEAM_NUMBER HAVE_TEAM
#endif
#ifndef HAVE_TEAM_NUMBER_TEAM
#define HAVE_TEAM_NUMBER_TEAM HAVE_TEAM_NUMBER
#endif
#ifndef HAVE_FORM_TEAM
#define HAVE_FORM_TEAM HAVE_TEAM
#endif
#ifndef HAVE_SYNC_TEAM
#define HAVE_SYNC_TEAM HAVE_TEAM
#endif
#ifndef HAVE_CHANGE_TEAM
#define HAVE_CHANGE_TEAM HAVE_TEAM
#endif
#ifndef HAVE_CHANGE_TEAM_ASSOC
#define HAVE_CHANGE_TEAM_ASSOC HAVE_CHANGE_TEAM
#endif

#ifndef HAVE_COARRAY
#define HAVE_COARRAY 1
#endif
#ifndef HAVE_MAIN_COARRAY
#define HAVE_MAIN_COARRAY HAVE_COARRAY
#endif
#ifndef HAVE_MAIN_COARRAY_ARRAY
#define HAVE_MAIN_COARRAY_ARRAY HAVE_COARRAY
#endif
#ifndef HAVE_ALLOC_COARRAY
#define HAVE_ALLOC_COARRAY HAVE_COARRAY
#endif
#ifndef HAVE_ALLOC_COARRAY_DEALLOC
#define HAVE_ALLOC_COARRAY_DEALLOC HAVE_ALLOC_COARRAY
#endif
#ifndef HAVE_ALLOC_COARRAY_CLEANUP
#define HAVE_ALLOC_COARRAY_CLEANUP HAVE_ALLOC_COARRAY
#endif
#ifndef HAVE_SAVE_COARRAY
#define HAVE_SAVE_COARRAY HAVE_COARRAY
#endif
#ifndef HAVE_MODULE_COARRAY
#define HAVE_MODULE_COARRAY HAVE_COARRAY
#endif
#ifndef HAVE_COARRAY_INIT
#define HAVE_COARRAY_INIT HAVE_COARRAY
#endif
#ifndef HAVE_MODULE_COARRAY_INIT
#define HAVE_MODULE_COARRAY_INIT HAVE_COARRAY_INIT
#endif
#ifndef HAVE_COARRAY_LOCAL_ACCESS
#define HAVE_COARRAY_LOCAL_ACCESS HAVE_COARRAY
#endif

#ifndef HAVE_PUTGET
#define HAVE_PUTGET HAVE_COARRAY
#endif
#ifndef HAVE_PUTGET_INTRINSIC_SCALAR
#define HAVE_PUTGET_INTRINSIC_SCALAR HAVE_PUTGET
#endif
#ifndef HAVE_PUTGET_INTRINSIC_ARRAY_CONTIG
#define HAVE_PUTGET_INTRINSIC_ARRAY_CONTIG HAVE_PUTGET
#endif
#ifndef HAVE_PUTGET_INTRINSIC_ARRAY_STRIDED
#define HAVE_PUTGET_INTRINSIC_ARRAY_STRIDED HAVE_PUTGET
#endif

! coarray query intrinsics
#ifndef HAVE_COARRAY_QUERY
#define HAVE_COARRAY_QUERY HAVE_COARRAY
#endif
#ifndef HAVE_COBOUND
#define HAVE_COBOUND HAVE_COARRAY_QUERY
#endif
#ifndef HAVE_COSHAPE
#define HAVE_COSHAPE HAVE_COARRAY_QUERY
#endif
#ifndef HAVE_IMAGE_INDEX
#define HAVE_IMAGE_INDEX HAVE_COARRAY_QUERY
#endif
#ifndef HAVE_IMAGE_INDEX_TEAM
#define HAVE_IMAGE_INDEX_TEAM HAVE_IMAGE_INDEX
#endif
#ifndef HAVE_IMAGE_INDEX_TEAM_NUMBER
#define HAVE_IMAGE_INDEX_TEAM_NUMBER HAVE_IMAGE_INDEX
#endif
#ifndef HAVE_THIS_IMAGE_COARRAY
#define HAVE_THIS_IMAGE_COARRAY HAVE_COARRAY_QUERY
#endif

#ifndef HAVE_EVENT
#define HAVE_EVENT HAVE_COARRAY
#endif
#ifndef HAVE_EVENT_TYPE
#define HAVE_EVENT_TYPE HAVE_EVENT
#endif
#ifndef HAVE_EVENT_POST_WAIT
#define HAVE_EVENT_POST_WAIT HAVE_EVENT
#endif
#ifndef HAVE_EVENT_POST_WAIT_ARRAY
#define HAVE_EVENT_POST_WAIT_ARRAY HAVE_EVENT
#endif
#ifndef HAVE_EVENT_QUERY
#define HAVE_EVENT_QUERY HAVE_EVENT
#endif

#ifndef HAVE_LOCK
#define HAVE_LOCK HAVE_COARRAY
#endif
#ifndef HAVE_LOCK_TYPE
#define HAVE_LOCK_TYPE HAVE_LOCK
#endif

#ifndef HAVE_NOTIFY
#define HAVE_NOTIFY HAVE_COARRAY
#endif
#ifndef HAVE_NOTIFY_TYPE
#define HAVE_NOTIFY_TYPE HAVE_NOTIFY
#endif
#ifndef HAVE_NOTIFY_SCALAR
#define HAVE_NOTIFY_SCALAR        ( HAVE_NOTIFY && HAVE_MAIN_COARRAY && HAVE_PUTGET_INTRINSIC_SCALAR )
#endif
#ifndef HAVE_NOTIFY_ARRAY_CONTIG
#define HAVE_NOTIFY_ARRAY_CONTIG  ( HAVE_NOTIFY && HAVE_MAIN_COARRAY && HAVE_PUTGET_INTRINSIC_ARRAY_CONTIG )
#endif
#ifndef HAVE_NOTIFY_ARRAY_STRIDED
#define HAVE_NOTIFY_ARRAY_STRIDED ( HAVE_NOTIFY && HAVE_MAIN_COARRAY && HAVE_PUTGET_INTRINSIC_ARRAY_STRIDED )
#endif

! Helper macros
#ifndef CPP_STRINGIFY_SOURCE
# if defined(__GFORTRAN__) || defined(_CRAYFTN) || defined(NAGFOR)
#  define CPP_STRINGIFY_SOURCE(x) "x"
# else
#  define CPP_STRINGIFY_SOURCE(x) #x
# endif
#endif

#define STATUS_(msg_expr,collective,counted) \
  BLOCK ; \
    character(len=:), allocatable :: stat_msg__ ; \
    allocate(character(0) :: stat_msg__) ; \
    stat_msg__ = msg_expr ; \
    call status(stat_msg__,collective,counted) ; \
  END BLOCK
#define STATUS(msg_expr)         STATUS_(msg_expr,.true.,.true.)
#define STATUS_NONCOLL(msg_expr) STATUS_(msg_expr,.false.,.true.)
#define STATUS_EXTRA(msg_expr)   STATUS_(msg_expr,.false.,.false.)

#define CHECK_TYPE_COMPLIANCE(subject_type, subject, is_team, min_size) \
  BLOCK ; \
    integer(c_int8_t), allocatable, target :: bytes(:) ; \
    bytes = transfer(subject, bytes) ; \
    call check_type(CPP_STRINGIFY_SOURCE(subject_type), is_team, min_size, \
                    storage_size(subject)/8, bytes); \
  END BLOCK
! check that an expression has a given integer value
#define CHECK_VALIK(expr, expect, kind) \
  BLOCK ; \
    integer kind :: cvi_tmp ; \
    cvi_tmp = (expr) ; \
    if (cvi_tmp /= (expect)) then ; \
      if (THIS_IMAGE() == 1) write(*,'(A,I0)') __FILE__//":"//tostring(__LINE__)//": ERROR: " // \
         CPP_STRINGIFY_SOURCE(expr) // " = ", cvi_tmp ; \
      fail_count = fail_count + 1 ; \
    end if ; \
  END BLOCK
#define CHECK_VALI(expr, expect) CHECK_VALIK(expr, expect, )
#define CHECK_VALI64(expr, expect) CHECK_VALIK(expr, expect, (int64))
! check that an expression has a given logical value
#define CHECK_VALL(expr, expect) \
  BLOCK ; \
    logical :: cvl_tmp ; \
    cvl_tmp = (expr) ; \
    if (cvl_tmp .neqv. (expect)) then ; \
      if (THIS_IMAGE() == 1) write(*,'(A,L1)') __FILE__//":"//tostring(__LINE__)//": ERROR: " // \
         CPP_STRINGIFY_SOURCE(expr) // " = ", cvl_tmp ; \
      fail_count = fail_count + 1 ; \
    end if ; \
  END BLOCK
#define CHECK_ASSERT(expr) CHECK_VALL((expr), .true.)

#define COARRAY_INT_INIT_VALUE 123456789
#if HAVE_COARRAY_INIT
#  define COARRAY_INT_INIT = COARRAY_INT_INIT_VALUE
#else
#  define COARRAY_INT_INIT
#endif
#if HAVE_MODULE_COARRAY_INIT
#  define MODULE_COARRAY_INT_INIT = COARRAY_INT_INIT_VALUE
#else
#  define MODULE_COARRAY_INT_INIT
#endif

module helpers
  USE, INTRINSIC :: ISO_FORTRAN_ENV
  USE, INTRINSIC :: ISO_C_BINDING, only: c_int8_t
  implicit none
  public
    integer :: fail_count = 0 
    integer :: status_count = 0

    ! FNV-1a 32-bit constants (stored in signed 32-bit two's complement)
    ! Offset basis: 0x811C9DC5 (-2128831035 in signed int32)
    ! FNV prime:    0x01000193 (16777619 in signed int32)
    integer(int32), parameter :: FNV_OFFSET_BASIS = int(z'811C9DC5', int32)
    integer(int32), parameter :: FNV_PRIME        = 16777619_int32
    integer(int32) :: current_hash = FNV_OFFSET_BASIS
  contains
    function tostring(int, width) result(res)
      integer, intent(in) :: int
      integer, intent(in), optional :: width
      character(len=:), allocatable :: res
      if (present(width)) then
        allocate(character(width) :: res)
        write(res, '(I0)') int
        res = adjustr(res)
      else
        allocate(character(128) :: res)
        write(res, '(I0)') int
        res = trim(adjustl(res))
      end if
    end function

    function element(intarr, idx) result(res)
      integer, intent(in) :: intarr(*), idx
      integer :: res
      res = intarr(idx)
    end function

    function hexdump(arr) result(res)
      integer(c_int8_t), intent(in) :: arr(:)
      character(len=:), allocatable :: res
      character(len=4096) :: buf
      write(buf, '(*(Z2, 1X))') arr
      res = trim(buf)
    end function
    subroutine sync_all
#   if HAVE_SYNC_ALL
      SYNC ALL
#   endif
    end subroutine
    subroutine flush_all
      flush output_unit
      flush error_unit
    end subroutine
    subroutine update_hash(str)
        character(len=*), intent(in) :: str
        integer :: i
        integer(int32) :: byte_val

        do i = 1, len(str)
            ! Mask to lower 8 bits to safely treat character code as an unsigned byte
            byte_val = iand(ichar(str(i:i), kind=int32), int(z'FF', int32))
            current_hash = ieor(current_hash, byte_val)
            current_hash = current_hash * FNV_PRIME
        end do
    end subroutine
    subroutine status(str, collective, counted)
      character(len=*), intent(in) :: str
      logical, optional, intent(in) :: collective
      logical, optional, intent(in) :: counted
      logical :: coll, count
      if (present(collective)) then; coll = collective ;else; coll = .true.; end if
      if (present(counted)) then; count = counted ;else; count = .true.; end if
      if (count) status_count = status_count + 1
      call flush_all
      if (coll) call sync_all
      if (THIS_IMAGE() == 1) then
        write(*,'(A)') str
        call flush_all
        if (count) call update_hash(str)
      end if
      if (coll) call sync_all
    end subroutine

end module ! helpers

subroutine test_save_extern_coarray()
#if HAVE_SAVE_COARRAY
  use helpers
  implicit none
  logical, save :: once = .true.
  integer, save :: esc_int_1[*]         COARRAY_INT_INIT
  integer, save :: esc_int_2[2,*]       COARRAY_INT_INIT
  integer, save :: esc_int_3[2:3,4:5,*] COARRAY_INT_INIT

  if (once) then
    once = .false.
    STATUS_NONCOLL("Testing external SAVE coarrays...")
#  if HAVE_COARRAY_LOCAL_ACCESS
#   if HAVE_COARRAY_INIT
      CHECK_VALI(esc_int_1, COARRAY_INT_INIT_VALUE)
      CHECK_VALI(esc_int_2, COARRAY_INT_INIT_VALUE)
      CHECK_VALI(esc_int_3, COARRAY_INT_INIT_VALUE)
#   endif
    esc_int_1 = 1
    esc_int_2 = 2
    esc_int_3 = 3
  else
    CHECK_VALI(esc_int_1, 1)
    CHECK_VALI(esc_int_2, 2)
    CHECK_VALI(esc_int_3, 3)
#  endif
  end if
#endif
end subroutine

module coarrays
  implicit none
  
# if HAVE_MODULE_COARRAY
  integer :: msc_int_1[*]          MODULE_COARRAY_INT_INIT
  integer :: msc_int_2[2,*]        MODULE_COARRAY_INT_INIT
  integer :: msc_int_3[2:3,4:5,*]  MODULE_COARRAY_INT_INIT
# endif

  public
  
  contains
  subroutine test_module_coarray()
# if HAVE_MODULE_COARRAY
    use helpers
    implicit none
    logical, save :: once = .true.

    if (once) then
      once = .false.
      STATUS_NONCOLL("Testing module SAVE coarrays...")
#    if HAVE_COARRAY_LOCAL_ACCESS
#     if HAVE_MODULE_COARRAY_INIT
        CHECK_VALI(msc_int_1, COARRAY_INT_INIT_VALUE)
        CHECK_VALI(msc_int_2, COARRAY_INT_INIT_VALUE)
        CHECK_VALI(msc_int_3, COARRAY_INT_INIT_VALUE)
#     endif
      msc_int_1 = 1
      msc_int_2 = 2
      msc_int_3 = 3
    else
      CHECK_VALI(msc_int_1, 1)
      CHECK_VALI(msc_int_2, 2)
      CHECK_VALI(msc_int_3, 3)
#    endif
    end if
#  endif
  end subroutine
end module

program native_multi_image
  USE, INTRINSIC :: ISO_FORTRAN_ENV
  USE, INTRINSIC :: ISO_C_BINDING, only: c_int8_t
  use helpers
  use coarrays
  implicit none

  type :: dummy_team_descriptor
  end type
  type :: dummy_team_type
    type(dummy_team_descriptor), pointer :: info => null()
  end type

#if HAVE_CO_BROADCAST_DERIVED_POD
  type :: bcast_parent_type
    integer :: ap(4)
  end type
  type :: bcast_val_type
    integer :: val
  end type
  type, extends(bcast_parent_type) :: bcast_type
    integer :: ax(3)
    type(bcast_val_type) :: val
    integer :: sy
  end type
  type(bcast_type) :: bcast_var(4)
#endif

  integer :: me, ni, peer, i, j, ia(3)
  character(len=10) :: c, ca(3)
# if HAVE_FORM_TEAM
  integer :: team_id
  type(TEAM_TYPE) :: subteam
# endif
# if HAVE_GET_TEAM
  type(TEAM_TYPE) :: tmpteam
# endif
# if HAVE_TEAM_TYPE
  type(TEAM_TYPE) :: default_team
# endif
# if HAVE_MAIN_COARRAY
  logical :: sca_log_1[*]
  integer :: sca_int_1[*]     COARRAY_INT_INIT
  integer :: sca_int_2[2,*]   COARRAY_INT_INIT
  integer :: sca_int_3[2,3,*] COARRAY_INT_INIT
# endif
# if HAVE_MAIN_COARRAY_ARRAY
  integer :: sca_int100_1(100)[*]     COARRAY_INT_INIT
  integer :: sca_int100_2(100)[2,*]   COARRAY_INT_INIT
  integer :: sca_int100_3(100)[2,3,*] COARRAY_INT_INIT
# endif
# if HAVE_ALLOC_COARRAY
  integer, allocatable :: aca_int_1[:]
  integer, allocatable :: aca_int_2[:,:]
  integer, allocatable :: aca_int_3[:,:,:]
# endif
# if HAVE_EVENT_TYPE
      type(event_type), target :: default_event[*]
      type(event_type) :: test_event[*]
      type(event_type), allocatable :: test_event_arr(:)[:]
# endif
# if HAVE_NOTIFY_TYPE
      type(notify_type), target :: default_notify[*]
      type(notify_type) :: test_notify[*]
      type(notify_type), allocatable :: test_notify_arr(:)[:]
# endif
# if HAVE_LOCK_TYPE
      type(lock_type), target :: default_lock[*]
# endif

  me = THIS_IMAGE()
  ni = NUM_IMAGES()
  peer = MIN(IEOR(me-1,1)+1, ni)

  write(*,'(A,I0,A,I0,A)') "Hello, world! From image ", me, " of ", ni, " images"

# if SET_EXCEPTIONS
    block 
       ! deliberately trigger IEEE arithmetic exceptions: INEXACT and UNDERFLOW
       real :: r
       r = 1e-30
       r = r + r * r
      write (*,*) r
    end block
# endif

# if HAVE_SYNC_ALL
    STATUS("Testing SYNC ALL...")
    call sync_all
# endif

# if HAVE_SYNC_MEMORY
    STATUS("Testing SYNC MEMORY...")
    SYNC MEMORY
# endif

# if HAVE_SYNC_IMAGES
    STATUS("Testing SYNC IMAGES...")
    SYNC IMAGES(*)
    SYNC IMAGES(peer)
    SYNC IMAGES([peer])
    if (me /= peer) SYNC IMAGES([me, peer])
#endif

# if HAVE_IMAGE_STATUS
    STATUS("Testing IMAGE_STATUS...")
    CHECK_VALI(IMAGE_STATUS(1),0)
    CHECK_VALI(IMAGE_STATUS(me),0)
    CHECK_VALI(IMAGE_STATUS(ni),0)
# endif

# if HAVE_FAILED_IMAGES
    STATUS("Testing FAILED_IMAGES...")
    block
      integer, allocatable :: aa(:)
      aa = FAILED_IMAGES()
      CHECK_VALI(SIZE(aa),0)
    end block
# endif

# if HAVE_STOPPED_IMAGES
    STATUS("Testing STOPPED_IMAGES...")
    block
      integer, allocatable :: aa(:)
      aa = STOPPED_IMAGES()
      CHECK_VALI(SIZE(aa),0)
    end block
# endif

# if HAVE_CO_SUM
    STATUS("Testing CO_SUM...")
    i = me
    ia = me
    call CO_SUM(i)
    CHECK_VALI(i,ni*(ni+1)/2)
    call CO_SUM(i,1)
    call CO_SUM(ia)
    CHECK_ASSERT(all(ia == ni*(ni+1)/2))
    call CO_SUM(ia,1)
# endif
# if HAVE_CO_MIN
    STATUS("Testing CO_MIN...")
    i = 10*(ni-me+1)
    ia = i
    call CO_MIN(i)
    CHECK_VALI(i,10)
    call CO_MIN(i,1)
    call CO_MIN(ia)
    CHECK_ASSERT(all(ia == 10))
    call CO_MIN(ia,1)
    c = tostring(10*(ni-me+1), len(c))
    ca = c
#   if VERBOSE
      write(*,'(I3,A,A)') THIS_IMAGE(), ": BEFORE CO_MIN(CHARACTER): ", c
#   endif
    call CO_MIN(c)
#   if VERBOSE
      write(*,'(I3,A,A)') THIS_IMAGE(), ": AFTER  CO_MIN(CHARACTER): ", c
#   endif
    CHECK_ASSERT(c == tostring(10, len(c)))
    call CO_MIN(c,1)
    call CO_MIN(ca)
    CHECK_ASSERT(all(ca == tostring(10, len(c))))
    call CO_MIN(ca,1)
# endif
# if HAVE_CO_MAX
    STATUS("Testing CO_MAX...")
    i = 100*me
    ia = i
    call CO_MAX(i)
    CHECK_VALI(i,100*ni)
    call CO_MAX(i,1)
    call CO_MAX(ia)
    CHECK_ASSERT(all(ia == 100*ni))
    call CO_MAX(ia,1)
    c = tostring(100*me, len(c))
    ca = c
#   if VERBOSE
      write(*,'(I3,A,A)') THIS_IMAGE(), ": BEFORE CO_MAX(CHARACTER): ", c
#   endif
    call CO_MAX(c)
#   if VERBOSE
      write(*,'(I3,A,A)') THIS_IMAGE(), ": AFTER  CO_MAX(CHARACTER): ", c
#   endif
    CHECK_ASSERT(c == tostring(100*ni, len(c)))
    call CO_MAX(c,1)
    call CO_MAX(ca)
    CHECK_ASSERT(all(ca == tostring(100*ni, len(c))))
    call CO_MAX(ca,1)
# endif
# if HAVE_CO_BROADCAST
    STATUS("Testing CO_BROADCAST(intrinsic)...")
    i = me*1000
    ia = i
    call CO_BROADCAST(i,1)
    CHECK_VALI(i,1000)
    call CO_BROADCAST(ia,1)
    CHECK_ASSERT(all(ia == 1000))
    c = "hello"
    ca = c
    call CO_BROADCAST(c,1)
    CHECK_ASSERT(c == 'hello')
    call CO_BROADCAST(ca,1)
    CHECK_ASSERT(all(ca == 'hello'))
# endif
# if HAVE_CO_BROADCAST_DERIVED_POD
    STATUS("Testing CO_BROADCAST(derived:pod)...")
    do i=1,size(bcast_var)
      bcast_var(i)%ap = me
      bcast_var(i)%ax = me*10
      bcast_var(i)%sy = me*100
      bcast_var(i)%val%val = me*1000
    end do
    call CO_BROADCAST(bcast_var,ni)
    do i=1,size(bcast_var)
      CHECK_VALI(bcast_var(i)%val%val, ni*1000)
      CHECK_VALI(bcast_var(i)%sy, ni*100)
      CHECK_ASSERT(all(bcast_var(i)%ap == ni))
      CHECK_ASSERT(all(bcast_var(i)%ax == ni*10))
    end do
# endif

# if HAVE_TEAM_TYPE
      CHECK_TYPE_COMPLIANCE(TEAM_TYPE, default_team, .true., 0)
# endif
# if HAVE_GET_TEAM
    STATUS("Testing GET_TEAM...")
    tmpteam = GET_TEAM(CURRENT_TEAM)
#   if HAVE_THIS_IMAGE_TEAM
      CHECK_VALI(THIS_IMAGE(tmpteam),THIS_IMAGE())
#   endif
    tmpteam = GET_TEAM(INITIAL_TEAM)
#   if HAVE_NUM_IMAGES_TEAM
      CHECK_VALI(NUM_IMAGES(tmpteam),NUM_IMAGES())
#   endif
    tmpteam = GET_TEAM()
#   if HAVE_TEAM_NUMBER_TEAM
      CHECK_VALI(TEAM_NUMBER(tmpteam),-1)
#   endif
# endif
# if HAVE_TEAM_NUMBER
    STATUS("Testing TEAM_NUMBER...")
    CHECK_VALI(TEAM_NUMBER(), -1)
# endif
# if HAVE_FORM_TEAM
    STATUS("Testing FORM TEAM...")
    team_id = merge(1, 2, me <= (ni+1)/2)
    FORM TEAM(team_id, subteam)
# endif
# if HAVE_SYNC_TEAM
    STATUS("Testing SYNC TEAM...")
    SYNC TEAM(subteam)
# endif
# if HAVE_CHANGE_TEAM
    STATUS("Testing CHANGE TEAM...")
    CHANGE TEAM(subteam &
#    if HAVE_CHANGE_TEAM_ASSOC
#      if HAVE_MAIN_COARRAY
         , assoc_int[*] => sca_int_2 &
#      endif
#      if HAVE_MAIN_COARRAY_ARRAY
         , assoc_int100[3,*] => sca_int100_1 &
#      endif
#    endif
    )
      write(*,'(I3,A,I3,A,I3,A,I3)') me, ': Inside CHANGE TEAM construct: ', THIS_IMAGE(), ' of ', NUM_IMAGES(), ' in team number ', team_id
#    if !(__flang_major__ == 22 && __flang_minor__ == 1 && __flang_patchlevel__ < 3) /* avoid llvm #171048 */
      CHECK_ASSERT(THIS_IMAGE() >= 1)
      CHECK_ASSERT(THIS_IMAGE() <= NUM_IMAGES())
      CHECK_ASSERT(NUM_IMAGES() <= (ni+1)/2)
#     if HAVE_TEAM_NUMBER
        CHECK_VALI(TEAM_NUMBER(), team_id)
#     endif
#     if HAVE_THIS_IMAGE_TEAM
        CHECK_VALI(THIS_IMAGE(subteam),THIS_IMAGE())
#       if HAVE_GET_TEAM
        CHECK_VALI(THIS_IMAGE(GET_TEAM()),THIS_IMAGE())
        CHECK_VALI(THIS_IMAGE(TEAM=GET_TEAM(INITIAL_TEAM)),me)
#       endif
#     endif
#     if HAVE_NUM_IMAGES_TEAM
        CHECK_VALI(NUM_IMAGES(subteam),NUM_IMAGES())
#       if HAVE_GET_TEAM
        CHECK_VALI(NUM_IMAGES(GET_TEAM()),NUM_IMAGES())
        CHECK_VALI(NUM_IMAGES(TEAM=GET_TEAM(INITIAL_TEAM)),ni)
#       endif
#     endif
#     if HAVE_TEAM_NUMBER_TEAM
        CHECK_VALI(TEAM_NUMBER(subteam),team_id)
#       if HAVE_GET_TEAM
        CHECK_VALI(TEAM_NUMBER(GET_TEAM()),team_id)
        CHECK_VALI(TEAM_NUMBER(TEAM=GET_TEAM(INITIAL_TEAM)),-1)
#       endif
#     endif
#     if HAVE_IMAGE_STATUS_TEAM
        CHECK_VALI(IMAGE_STATUS(1,subteam),0)
        CHECK_VALI(IMAGE_STATUS(THIS_IMAGE(),TEAM=subteam),0)
        CHECK_VALI(IMAGE_STATUS(NUM_IMAGES(),TEAM=subteam),0)
#     endif
#     if HAVE_FAILED_IMAGES_TEAM
        block
          integer, allocatable :: aa(:)
          aa = FAILED_IMAGES(subteam)
          CHECK_VALI(SIZE(aa),0)
        end block
#     endif
#     if HAVE_STOPPED_IMAGES_TEAM
        block
          integer, allocatable :: aa(:)
          aa = STOPPED_IMAGES(subteam)
          CHECK_VALI(SIZE(aa),0)
        end block
#     endif
#    endif
    END TEAM
    call sync_all
#   if HAVE_TEAM_NUMBER
      CHECK_VALI(TEAM_NUMBER(), -1)
#   endif
# endif

# if HAVE_MAIN_COARRAY
#   if HAVE_COARRAY_INIT
    STATUS("Testing main program coarray initialization...")
    CHECK_VALI(sca_int_1, COARRAY_INT_INIT_VALUE)
    CHECK_VALI(sca_int_2, COARRAY_INT_INIT_VALUE)
    CHECK_VALI(sca_int_3, COARRAY_INT_INIT_VALUE)
#   endif
#   if HAVE_COBOUND
    STATUS("Testing LCOBOUND/UCOBOUND...")
    if (THIS_IMAGE() == 1) then
      write(*,'(A,2I3)') "  lcobound(sca_int_2) = ", LCOBOUND(sca_int_2)
      write(*,'(A,2I3)') "  ucobound(sca_int_2) = ", UCOBOUND(sca_int_2)
      write(*,'(A,3I3)') "  lcobound(sca_int_3) = ", LCOBOUND(sca_int_3)
      write(*,'(A,3I3)') "  ucobound(sca_int_3) = ", UCOBOUND(sca_int_3)
    end if
    block
      integer :: co3(3)
      integer(int64) :: co3_64(3)
      CHECK_ASSERT(all(LCOBOUND(sca_int_3) == 1))
      CHECK_ASSERT(all(LCOBOUND(sca_int_3, kind=int64) == 1_int64))
      co3 =    UCOBOUND(sca_int_3)
      co3_64 = UCOBOUND(sca_int_3, kind=int64)
      CHECK_ASSERT(all(co3(1:2) == [2,3]))
      CHECK_ASSERT(co3(3) >= 1)
      CHECK_ASSERT(all(co3_64(1:2) == [2_int64,3_int64]))
      CHECK_ASSERT(co3_64(3) >= 1_int64)
    end block
    CHECK_VALI(LCOBOUND(sca_int_2, dim=1), 1)
    CHECK_VALI(UCOBOUND(sca_int_2, dim=1), 2)
    CHECK_VALI(LCOBOUND(sca_int_3, dim=1), 1)
    CHECK_VALI(LCOBOUND(sca_int_3, dim=2), 1)
    CHECK_VALI(LCOBOUND(sca_int_3, dim=3), 1)
    CHECK_VALI(UCOBOUND(sca_int_3, dim=1), 2)
    CHECK_VALI(UCOBOUND(sca_int_3, dim=2), 3)
    CHECK_VALI64(LCOBOUND(sca_int_3, dim=2, kind=int64), 1)
    CHECK_VALI64(UCOBOUND(sca_int_3, dim=2, kind=int64), 3)
#   endif
#   if HAVE_COSHAPE
    STATUS("Testing COSHAPE...")
    if (THIS_IMAGE() == 1) then
      write(*,'(A,3I3)') "  coshape(sca_int_3) = ", COSHAPE(sca_int_3)
    end if
    block
      integer :: co3(3)
      integer(int64) :: co3_64(3)
      co3 =    COSHAPE(sca_int_3)
      co3_64 = COSHAPE(sca_int_3, kind=int64)
      CHECK_ASSERT(all(co3(1:2) == [2,3]))
      CHECK_ASSERT(co3(3) >= 1)
      CHECK_ASSERT(all(co3_64(1:2) == [2_int64,3_int64]))
      CHECK_ASSERT(co3_64(3) >= 1_int64)
    end block
#   endif
#   if HAVE_IMAGE_INDEX
    STATUS("Testing IMAGE_INDEX...")
    CHECK_VALI(IMAGE_INDEX(sca_int_1, [1]), 1) 
    CHECK_VALI(IMAGE_INDEX(sca_int_1, [ni]), ni) 
    CHECK_VALI(IMAGE_INDEX(sca_int_2, [1,1]), 1) 
    CHECK_VALI(IMAGE_INDEX(sca_int_3, [1,1,1]), 1) 
#    if HAVE_TEAM
#      if HAVE_IMAGE_INDEX_TEAM_NUMBER
       CHECK_VALI(IMAGE_INDEX(sca_int_1, [1],     team_number=-1), 1) 
       CHECK_VALI(IMAGE_INDEX(sca_int_1, [ni],    team_number=-1), ni) 
       CHECK_VALI(IMAGE_INDEX(sca_int_2, [1,1],   team_number=-1), 1) 
       CHECK_VALI(IMAGE_INDEX(sca_int_3, [1,1,1], team_number=-1), 1) 
#      endif
#      if HAVE_IMAGE_INDEX_TEAM && HAVE_GET_TEAM
       ! affected by llvm-project issue #205953
       CHECK_VALI(IMAGE_INDEX(sca_int_1, [1],     GET_TEAM()), 1) 
#      ifndef __GFORTRAN__
       ! ICE's gfortran 16:
       CHECK_VALI(IMAGE_INDEX(sca_int_1, [ni], GET_TEAM()), ni) 
#      endif
       CHECK_VALI(IMAGE_INDEX(sca_int_2, [1,1],   GET_TEAM()), 1) 
       CHECK_VALI(IMAGE_INDEX(sca_int_3, [1,1,1], GET_TEAM()), 1) 
#      endif
#     endif
#   endif
#   if HAVE_THIS_IMAGE_COARRAY
    STATUS("Testing THIS_IMAGE(coarray)...")
    if (THIS_IMAGE() == NUM_IMAGES()) then
      write(*,'(I3,A,I3)')  me, ": this_image(sca_int_1) = ", THIS_IMAGE(sca_int_1)
      write(*,'(I3,A,2I3)') me, ": this_image(sca_int_2) = ", THIS_IMAGE(sca_int_2)
      write(*,'(I3,A,3I3)') me, ": this_image(sca_int_3) = ", THIS_IMAGE(sca_int_3)
    end if
    CHECK_VALI(element(THIS_IMAGE(sca_int_1),1), THIS_IMAGE())
    CHECK_VALI(THIS_IMAGE(sca_int_3, dim=1), element(THIS_IMAGE(sca_int_3),1))
    CHECK_VALI(THIS_IMAGE(sca_int_3, dim=2), element(THIS_IMAGE(sca_int_3),2))
    CHECK_VALI(THIS_IMAGE(sca_int_3, dim=3), element(THIS_IMAGE(sca_int_3),3))
    if (THIS_IMAGE() == 1) then
      CHECK_ASSERT(all(THIS_IMAGE(sca_int_2) == 1))
      CHECK_ASSERT(all(THIS_IMAGE(sca_int_3) == 1))
    else
      CHECK_ASSERT(all(THIS_IMAGE(sca_int_2) >= 1))
      CHECK_ASSERT(all(THIS_IMAGE(sca_int_3) >= 1))
      CHECK_ASSERT(any(THIS_IMAGE(sca_int_2) > 1))
      CHECK_ASSERT(any(THIS_IMAGE(sca_int_3) > 1))
    end if
#   endif
#   if HAVE_PUTGET_INTRINSIC_SCALAR
    STATUS("Testing put/get intrinsic scalar...")
    sca_int_1 = THIS_IMAGE()
    call sync_all
    i = sca_int_1[peer] ! get
    if (i /= peer) then
      write(*,'(*(A,I3))')  "FAIL: get sca_int_1[peer] = ", i, " expected = ", peer
      fail_count = fail_count + 1
    end if
    call sync_all
    sca_int_1[peer] = THIS_IMAGE() ! put
    call sync_all
    i = sca_int_1
    if (i /= peer) then
      write(*,'(*(A,I3))')  "FAIL: put to sca_int_1 = ", i, " expected = ", peer
      fail_count = fail_count + 1
    end if
#   endif
# endif
# if HAVE_MAIN_COARRAY_ARRAY
#   if HAVE_COARRAY_INIT
    STATUS("Testing main program array coarray initialization...")
    CHECK_VALI(sca_int100_1(3), COARRAY_INT_INIT_VALUE)
    CHECK_VALI(sca_int100_2(4), COARRAY_INT_INIT_VALUE)
    CHECK_VALI(sca_int100_3(5), COARRAY_INT_INIT_VALUE)
#   endif
#   if HAVE_PUTGET_INTRINSIC_ARRAY_CONTIG
    STATUS("Testing put/get intrinsic array (contiguous)...")
    sca_int100_1 = me
    call sync_all
    ia = sca_int100_1(10:12)[peer] ! get
    if (any(ia /= peer)) then
      write(*,'(A,3I0,A,I3)')  "FAIL: get sca_int100_1[peer] = ", ia, " expected = ", peer
      fail_count = fail_count + 1
    end if
    call sync_all
    sca_int100_1(20:22)[peer] = me ! put
    call sync_all
    ia = sca_int100_1(20:22)
    if (any(ia /= peer)) then
      write(*,'(A,3I0,A,I3)')  "FAIL: put to sca_int100_1 = ", ia, " expected = ", peer
      fail_count = fail_count + 1
    end if
#   endif
#   if HAVE_PUTGET_INTRINSIC_ARRAY_STRIDED
    STATUS("Testing put/get intrinsic array (strided 1D)...")
    sca_int100_1 = me
    call sync_all
    ia = -1
    ia(1:3:2) = sca_int100_1(10:12:2)[peer] ! get
    if (any(ia /= [peer, -1, peer])) then
      write(*,'(A,3I0,A,3I0)')  "FAIL: get sca_int100_1[peer] = ", ia, " expected = ", [peer, -1, peer]
      fail_count = fail_count + 1
    end if
    call sync_all
    sca_int100_1(20:22:2)[peer] = me ! put
    call sync_all
    ia = sca_int100_1(20:22)
    if (any(ia /= [peer, me, peer])) then
      write(*,'(A,3I0,A,3I0)')  "FAIL: put to sca_int100_1 = ", ia, " expected = ", [peer, me, peer]
      fail_count = fail_count + 1
    end if
#   endif
# endif

# if HAVE_ALLOC_COARRAY
  STATUS("Testing coarray allocation...")
  CHECK_VALL(ALLOCATED(aca_int_1), .false.)
  CHECK_VALL(ALLOCATED(aca_int_2), .false.)
  CHECK_VALL(ALLOCATED(aca_int_3), .false.)

  allocate(aca_int_1[*])
  CHECK_VALL(ALLOCATED(aca_int_1), .true.)

  allocate(aca_int_2[10:11,*], aca_int_3[100:101,200:202,*])
  CHECK_VALL(ALLOCATED(aca_int_2), .true.)
  CHECK_VALL(ALLOCATED(aca_int_3), .true.)

#   if HAVE_ALLOC_COARRAY_DEALLOC
    STATUS("Testing coarray deallocation...")
    deallocate(aca_int_1)
    CHECK_VALL(ALLOCATED(aca_int_1), .false.)

    deallocate(aca_int_2, aca_int_3)
    CHECK_VALL(ALLOCATED(aca_int_2), .false.)
    CHECK_VALL(ALLOCATED(aca_int_3), .false.)
#   endif
# endif

  call sync_all
  call test_allocatable_coarray
  call test_allocatable_coarray

  call sync_all
  if (MOD(THIS_IMAGE(),2) == 1) then
    call test_save_extern_coarray
    call test_save_extern_coarray
  end if

  call sync_all
  if (MOD(THIS_IMAGE(),2) == 1) then
    call test_module_coarray
    call test_module_coarray
  end if

# if HAVE_EVENT_TYPE
  CHECK_TYPE_COMPLIANCE(EVENT_TYPE, default_event, .false., 64)
# endif

# if HAVE_EVENT_QUERY
    STATUS("Testing event_query...")
    j = 666
    call EVENT_QUERY(test_event, j)
    CHECK_VALI(j, 0)
# endif

# if HAVE_EVENT_POST_WAIT
    STATUS("Testing event post / event wait...")
    if (THIS_IMAGE() == 1) then
      event post (test_event)
      event post (test_event[1])
#     if HAVE_EVENT_QUERY
        j = 0
        call EVENT_QUERY(test_event, j)
        if (j < 2) then
          write(*,'(A,I3,A)')  "FAIL: event_query returned ", j, " expected >= 2"
          fail_count = fail_count + 1
        end if
#     endif
      event wait (test_event)
      event wait (test_event, until_count=NUM_IMAGES())
#     if HAVE_EVENT_QUERY
        j = 666
        call EVENT_QUERY(test_event, j)
        CHECK_VALI(j, 0)
#     endif
    else
      event post (test_event[1])
    end if
# endif
# if HAVE_EVENT_POST_WAIT_ARRAY
    STATUS("Testing event post / event wait (allocatable array)...")
    allocate(test_event_arr(4)[*])
#   ifdef _CRAYFTN
      ! workaround an initialization race seen on CCE 21
      sync all
#   endif
    if (THIS_IMAGE() == 1) then
      do i = 1, size(test_event_arr)
        event post (test_event_arr(i))
        event post (test_event_arr(i)[1])
#       if HAVE_EVENT_QUERY
          j = 0
          call EVENT_QUERY(test_event_arr(i), j)
          if (j < 2) then
            write(*,'(A,I3,A)')  "FAIL: event_query returned ", j, " expected >= 2"
            fail_count = fail_count + 1
          end if
#       endif
        event wait (test_event_arr(i))
        event wait (test_event_arr(i), until_count=NUM_IMAGES())
#       if HAVE_EVENT_QUERY
          j = 666
          call EVENT_QUERY(test_event_arr(i), j)
          CHECK_VALI(j, 0)
#       endif
      end do
    else
      do i = 1, size(test_event_arr)
        event post (test_event_arr(i)[1])
#       if HAVE_EVENT_QUERY
          j = 666
          call EVENT_QUERY(test_event_arr(i), j)
          CHECK_VALI(j, 0)
#       endif
      end do
    end if
    deallocate(test_event_arr)
# endif

# if HAVE_NOTIFY_TYPE
  CHECK_TYPE_COMPLIANCE(NOTIFY_TYPE, default_notify, .false., 64)
# endif

# if HAVE_NOTIFY_SCALAR
    STATUS("Testing notified intrinsic scalar put...")
    sca_int_1 = -666
    sca_log_1 = .false.
    call sync_all
    do i = 1, 100
      sca_int_1[peer, NOTIFY=test_notify] = me*1000 + i
      NOTIFY WAIT (test_notify)
      CHECK_VALI(sca_int_1, peer*1000 + i)
      sca_log_1[peer, NOTIFY=test_notify] = (mod(i,2) == 1)
      NOTIFY WAIT (test_notify)
      CHECK_VALL(sca_log_1, (mod(i,2) == 1))
    end do
# endif

# if HAVE_NOTIFY_ARRAY_CONTIG
    STATUS("Testing notified intrinsic array put (contiguous)...")
    sca_int100_1 = -666
    sca_log_1 = .false.
    call sync_all
    do i = 1, 40
      j = peer*1000 + i
      sca_int100_1(2*i:2*i+2)[peer, NOTIFY=test_notify] = me*1000 + i
      NOTIFY WAIT (test_notify)
      ia = sca_int100_1(2*i:2*i+2)
      if (any(ia /= j)) then
        write(*,'(A,3I0,A,I3)')  "FAIL: sca_int100_1 received: ", ia, " expected = ", j
        fail_count = fail_count + 1
      end if
      sca_log_1[peer, NOTIFY=test_notify] = (mod(i,2) == 1)
      NOTIFY WAIT (test_notify)
      CHECK_VALL(sca_log_1, (mod(i,2) == 1))
    end do
# endif

# if HAVE_NOTIFY_ARRAY_STRIDED
    STATUS("Testing notified intrinsic array put (strided 1D)...")
    sca_int100_1 = -1
    sca_log_1 = .false.
    call sync_all
    do i = 1, 20
      j = peer*1000 + i
      sca_int100_1(4*i:4*i+4:2)[peer, NOTIFY=test_notify] = me*1000 + i
      NOTIFY WAIT (test_notify)
      ia = sca_int100_1(4*i:4*i+4:2)
      if (any(ia /= j)) then
        write(*,'(A,3I0,A,I3)')  "FAIL: sca_int100_1 received: ", ia, " expected = ", j
        fail_count = fail_count + 1
      end if
      CHECK_VALI(sca_int100_1(4*i+1),-1)
      CHECK_VALI(sca_int100_1(4*i+3),-1)
      sca_log_1[peer, NOTIFY=test_notify] = (mod(i,2) == 1)
      NOTIFY WAIT (test_notify)
      CHECK_VALL(sca_log_1, (mod(i,2) == 1))
    end do
# endif

# if HAVE_LOCK_TYPE
  CHECK_TYPE_COMPLIANCE(LOCK_TYPE, default_lock, .false., 64)
# endif

  call sync_all
  write(*,'(A,I0,A,I0,A)') "Goodbye from image ", me, " of ", ni, " images"

  ! explicit flush for now until we have multi-image stop support
  call flush_all
  call sync_all
  block
    character(len=8) :: hex_str
    write(hex_str, '(Z8.8)') current_hash
    STATUS(tostring(status_count)//" tests executed ("//hex_str//")")
  end block
  if (fail_count > 0) then
    STATUS("ERROR: "//tostring(fail_count)//" test checks FAILED.")
  else
    STATUS("All tests passed.")
  end if
#if IGNORE_FAILURES
  if (fail_count > 0) then
    STATUS("WARNING: Ignoring "//tostring(IGNORE_FAILURES)//" failures.")
    fail_count = MAX(0, fail_count - IGNORE_FAILURES)
  end if
#endif
  fail_count = MIN(fail_count, 255)
  stop fail_count

  contains
    subroutine test_allocatable_coarray()
#   if HAVE_ALLOC_COARRAY_CLEANUP
      implicit none
      logical, volatile, save :: once = .true.  ! volatile is workaround for flang optimizer bug
      integer, allocatable :: aca_int_1[:]
      integer, allocatable :: aca_int_2[:,:]
      integer, save, allocatable :: aca_int_3[:,:,:]
      if (once) then
        STATUS("Testing ALLOCATABLE coarray cleanup...")
      end if
#    if VERBOSE
      if (THIS_IMAGE() == 1) &
        write (*,*) once, "ENTRY:", ALLOCATED(aca_int_1), ALLOCATED(aca_int_2), ALLOCATED(aca_int_3)
#    endif
      CHECK_VALL(ALLOCATED(aca_int_1), .false.)
      CHECK_VALL(ALLOCATED(aca_int_2), .false.)
      CHECK_VALL(ALLOCATED(aca_int_3), .not. once)

      if (once) then
        ALLOCATE(aca_int_1[*])
        ALLOCATE(aca_int_2[2,*])
        ALLOCATE(aca_int_3[2,3,*])
        CHECK_VALL(ALLOCATED(aca_int_1), .true.)
        CHECK_VALL(ALLOCATED(aca_int_2), .true.)
        CHECK_VALL(ALLOCATED(aca_int_3), .true.)
      end if
#   if VERBOSE
      if (THIS_IMAGE() == 1) &
        write (*,*) once, "EXIT: ", ALLOCATED(aca_int_1), ALLOCATED(aca_int_2), ALLOCATED(aca_int_3)
#   endif
      once = .false.
#   endif
    end subroutine

    subroutine check_type(type_name, is_team, min_size, subject_size, default_bytes)
      character(len=*), intent(in) :: type_name
      logical, intent(in) :: is_team
      integer, intent(in) :: min_size, subject_size
      integer(c_int8_t), target, intent(in) :: default_bytes(:)
      character(len=:), allocatable :: diag
#   if HAVE_TEAM_TYPE
      type(TEAM_TYPE) :: team_var
      type(dummy_team_type) :: dummy_team_type_var
      integer, parameter :: reference_size = storage_size(dummy_team_type_var)/8
#   endif

      STATUS("Testing " // type_name // "...")

      if (subject_size /= size(default_bytes)) ERROR STOP "INTERNAL ERROR: representation size mismatch"

    if (TYPES_PRIF_COMPLIANT == 0) then
      STATUS_EXTRA("  (validation skipped)")
    else
      if (is_team) then
#     if HAVE_TEAM_TYPE
        ! check size, should be an exact match
        if (subject_size == reference_size) then
          diag = "pass"
        else
          diag = "FAIL (should be exactly " // tostring(reference_size) // " bytes)"
          fail_count = fail_count + 1
        end if
        STATUS_EXTRA("  Size of " // type_name // ": " // tostring(subject_size) // " bytes ==> " // diag)

        ! check default initialization
        dummy_team_type_var = transfer(team_var, dummy_team_type_var)
        if (.not. associated(dummy_team_type_var%info)) then
          diag = "pass"
        else
          diag = "FAIL (not default-initialized to null(): " // hexdump(default_bytes)// ")"
          fail_count = fail_count + 1
        end if
        STATUS_EXTRA("  Default init of " // type_name // " ==> " // diag)
#     endif
      else
#     if TYPES_IMPORT_PRIF
        diag = "(validation skipped)"
#     else
        ! check size, should not be less than min_size
        if (subject_size >= min_size) then
          diag = "pass"
        else
          diag = "FAIL (should be >= " // tostring(min_size) // " bytes)"
          fail_count = fail_count + 1
        end if
#     endif
        STATUS_EXTRA("  Size of " // type_name // ": " // tostring(subject_size) // " bytes ==> " // diag)

        ! check default initialization
        if (all(default_bytes == 0)) then
          diag = "pass"
        else
          diag = "FAIL (non-zero value at byte " // tostring((findloc(default_bytes /= 0, .true., dim=1))) // ": " // &
                 hexdump(default_bytes) // ")"
          fail_count = fail_count + 1
        end if
        STATUS_EXTRA("  Default init of " // type_name // " ==> " // diag)
      end if
    end if
    end subroutine
end program
#else
program native_multi_image
  stop "Native multi-image test disabled"
end program
#endif
