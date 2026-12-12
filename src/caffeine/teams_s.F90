! Copyright (c), The Regents of the University of California
! Terms of use are as specified in LICENSE.txt

#include "caffeine-version.h"
#include "assert_macros.h"

submodule(prif:prif_private_s) teams_s
  ! DO NOT ADD USE STATEMENTS HERE
  ! All use statements belong in prif_private_s.F90
  implicit none
contains

  module procedure prif_change_team
    call_assert(team_check(current_team))
    call_assert(team_check(team))
    call_assert_describe(associated(team%info%parent_team) .and. associated(team%info%parent_team, current_team%info), "Invalid CHANGE TEAM. New team was not created by FORM TEAM within current team.")
    call_assert(associated(current_team%info%child_heap_info))

    team%info%heap_start = current_team%info%child_heap_info%offset + current_team%info%heap_start
    team%info%heap_size = current_team%info%child_heap_info%size
    if (team%info%this_image == 1) then ! need to setup the heap for the team
      call caf_establish_mspace( &
          team%info%heap_mspace, &
          as_c_ptr(team%info%heap_start), &
          current_team%info%child_heap_info%size)
    end if
    current_team = team
    if (caf_have_child_teams()) then ! need to establish heap for child teams
      call caf_establish_child_heap
    end if
    call_assert(team_check(current_team))
    call prif_sync_all ! child team sync required by F23 11.1.5.2

    if (present(stat)) stat = 0
  end procedure

  module procedure prif_end_team
    type(prif_coarray_handle), allocatable :: teams_coarrays(:)
    integer :: num_coarrays_in_team, i
    type(prif_coarray_descriptor), pointer :: cdp

    call_assert(team_check(current_team))
    call_assert_describe(associated(current_team%info%parent_team), "Invalid END TEAM from the initial team.")

    ! deallocate the teams coarrays
    ! Currently we work to batch together all the deallocations into a single call
    ! to prif_deallocate_coarray(), in the hope it can amortize some costs
    num_coarrays_in_team = 0
    cdp => current_team%info%coarrays
    do while (associated(cdp))
      num_coarrays_in_team = num_coarrays_in_team + 1
      if (c_associated(cdp%next_handle)) then
        call c_f_pointer(cdp%next_handle, cdp)
      else
        exit
      end if
    end do
    if (num_coarrays_in_team > 0) then
      allocate(teams_coarrays(num_coarrays_in_team))
      cdp => current_team%info%coarrays
      do i = 1, num_coarrays_in_team-1
        teams_coarrays(i)%info = c_loc(cdp)
        call c_f_pointer(cdp%next_handle, cdp)
      end do
      teams_coarrays(num_coarrays_in_team)%info = c_loc(cdp)
      call prif_deallocate_coarrays(teams_coarrays, stat, errmsg, errmsg_alloc)
      nullify(current_team%info%coarrays)
    else
      ! child team sync required by F23 11.1.5.2,
      ! because we skipped the prif_deallocate_coarray call above that includes same
      call prif_sync_all
    end if

    ! set the current team back to the parent team
    current_team%info => current_team%info%parent_team
    call_assert(team_check(current_team))

    if (present(stat)) stat = 0
  end procedure

  module procedure prif_form_team
    call_assert(team_check(current_team))

    call prif_sync_memory

    ! indicates this is the first time we're creating a child team
    if (.not.caf_have_child_teams()) then
      allocate(current_team%info%child_heap_info)
      call caf_establish_child_heap
    end if

    block
      integer(c_int) :: new_index_
      if (present(new_index)) then
        new_index_ = new_index
      else
        new_index_ = 1
      end if

! DOB: The two allocates in this procedure do not have a corresponding deallocate, 
! because Fortran lacks a destroy team operation. We consider this to represent
! a defect in the Fortran design of teams.
! As such, team-specific state such as these data structures and the corresponding 
! team-related data structures in GASNet can never be reclaimed.
      allocate(team%info)
      team%info%parent_team => current_team%info
      call caf_form_team(current_team%info%gex_team, team%info%gex_team, team_number, new_index_)
      team%info%team_number = team_number
      team%info%this_image = caf_this_image(team%info%gex_team)
      team%info%num_images = caf_num_images(team%info%gex_team)

      if (present(new_index)) then
        if (new_index < 1 .or. new_index > team%info%num_images) then
          call prif_error_stop(.false._c_bool, stop_code_char="NEW_INDEX= specifier to FORM TEAM is out-of-range")
        end if
        if (new_index /= team%info%this_image) then
          call prif_error_stop(.false._c_bool, stop_code_char="NEW_INDEX= specifiers to FORM TEAM are not unique")
        end if
      end if
    end block

    call_assert(team_check(team))

    if (present(stat)) stat = 0
  end procedure

  module procedure prif_get_team
    call_assert(team_check(current_team))

    if (.not. present(level) .or. associated(current_team%info,initial_team)) then
      team = current_team
    else if (level == PRIF_CURRENT_TEAM) then
      team = current_team
    else if (level == PRIF_PARENT_TEAM) then
      team = prif_team_type(current_team%info%parent_team)
    else if (level == PRIF_INITIAL_TEAM) then
      team = prif_team_type(initial_team)
    else
      call prif_error_stop(.false._c_bool, stop_code_char="prif_get_team: invalid level")
    endif

    call_assert(team_check(team))
  end procedure

  module procedure prif_team_number
    if (present(team)) then
      call_assert(team_check(team))
      team_number = team%info%team_number
    else
      call_assert(team_check(current_team))
      team_number = current_team%info%team_number
    endif
  end procedure

end submodule
