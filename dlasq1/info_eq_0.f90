program test_dlasq1
    implicit none

    external dlasq1

    integer, parameter :: n = 3
    double precision :: d(n)
    double precision :: e(n)
    double precision :: work(4*n)
    integer :: info
    integer :: i

    ! Test data
    d = (/ &
        100.0d0, 50.0d0, 25.0d0 /)

    e = (/ &
        90.0d0, 40.0d0, 0.0d0 /)

    work = 0.0d0

    print *, 'D before DLASQ1:'
    do i = 1, n
        write(*,'(ES25.17E3)') d(i)
    end do

    print *
    print *, 'E before DLASQ1:'
    do i = 1, n
        write(*,'(ES25.17E3)') e(i)
    end do

    print *
    print *, 'WORK before DLASQ1:'
    do i = 1, 4*n
        write(*,'(ES25.17E3)') work(i)
    end do

    call dlasq1(n, d, e, work, info)

    print *
    print *, 'INFO = ', info

    print *
    print *, 'D after DLASQ1:'
    do i = 1, n
        write(*,'(ES25.17E3)') d(i)
    end do

    print *
    print *, 'E after DLASQ1:'
    do i = 1, n
        write(*,'(ES25.17E3)') e(i)
    end do

    print *
    print *, 'WORK after DLASQ1:'
    do i = 1, 4*n
        write(*,'(ES25.17E3)') work(i)
    end do

end program test_dlasq1