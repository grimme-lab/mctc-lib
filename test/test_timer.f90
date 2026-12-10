! This file is part of mctc-lib.
!
! Licensed under the Apache License, Version 2.0 (the "License");
! you may not use this file except in compliance with the License.
! You may obtain a copy of the License at
!
!     http://www.apache.org/licenses/LICENSE-2.0
!
! Unless required by applicable law or agreed to in writing, software
! distributed under the License is distributed on an "AS IS" BASIS,
! WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
! See the License for the specific language governing permissions and
! limitations under the License.

module test_timer
   use mctc_env_accuracy, only : wp, i8
   use mctc_env_testing, only : new_unittest, unittest_type, error_type, check
   use mctc_env_timer, only : timer_type, format_time
   implicit none
   private

   public :: collect_timer

contains

subroutine collect_timer(testsuite)

   type(unittest_type), allocatable, intent(out) :: testsuite(:)

   testsuite = [ &
      & new_unittest("format-time", test_format_time), &
      & new_unittest("push-pop-get", test_push_pop) &
      & ]

end subroutine collect_timer


subroutine test_format_time(error)

   type(error_type), allocatable, intent(out) :: error
   character(len=:), allocatable :: s, expected
   real(wp) :: t

   t = 1.234_wp
   s = format_time(t)
   expected = repeat(" ", 19) // "1.234 sec"

   call check(error, s, expected)

end subroutine test_format_time


subroutine test_push_pop(error)

   type(error_type), allocatable, intent(out) :: error
   type(timer_type) :: tmr
   real(wp) :: elapsed, stopped
   integer(i8) :: t0, tnow, rate

   ! Check availability of the system clock
   call system_clock(count_rate=rate)
   call check(error, rate > 0_i8, .true.)
   if (allocated(error)) return

   ! Start the timer record
   call tmr%push("test")

   ! Busy-wait for approximately 10 ms
   call system_clock(t0)
   do
      call system_clock(tnow)
      if (tnow - t0 >= max(1_i8, rate / 100_i8)) exit
   end do

   ! Check that the elapsed time is positive
   elapsed = tmr%get("test")
   call check(error, elapsed > 0.0_wp, .true.)
   if (allocated(error)) return

   ! Stop the timer record
   call tmr%pop()

   ! Check that the stopped time is at least the previously elapsed time
   stopped = tmr%get("test")
   call check(error, stopped >= elapsed, .true.)
   if (allocated(error)) return

   ! Check that the stopped timer remains unchanged
   call check(error, tmr%get("test") == stopped, .true.)
   if (allocated(error)) return

   ! Check that an unknown timer returns zero
   call check(error, tmr%get("unknown"), 0.0_wp)

end subroutine test_push_pop

end module test_timer
