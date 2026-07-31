program test_dormlq_blocked_left_no_transpose
    implicit none
    integer, parameter :: m = 33, n = 2, k = 33
    integer, parameter :: lda = m
    integer, parameter :: ldc = m
    integer, parameter :: lwork_lq = 10000
    integer, parameter :: lwork = 4170

    character(len=1) :: side, trans
    double precision :: a(lda, k), tau(k), c(ldc, n)
    double precision :: work_dormlq(lwork)
    double precision :: work_lq(lwork_lq)
    integer :: info, i, j
    integer :: lda_fixture, ldc_fixture

    external dgelqf, dormlq

    ! Initialize A with A(i,j) = i + j
    do j = 1, k
        do i = 1, m
            a(i,j) = dble(i + j)
        end do
    end do

    ! LQ factorization
    call dgelqf(m, k, a, lda, tau, work_lq, lwork_lq, info)

    ! Initialize C with C(i,j) = i * j
    do j = 1, n
        do i = 1, m
            c(i,j) = dble(i * j)
        end do
    end do

    work_dormlq = 0.0d0
    side = 'L'
    trans = 'N'

    lda_fixture = k
    ldc_fixture = n

    ! Print parseable output
    write(*,'(A)') '===META==='
    write(*,'(A,I0)') 'M ', m
    write(*,'(A,I0)') 'N ', n
    write(*,'(A,I0)') 'K ', k
    write(*,'(A,I0)') 'LDA ', lda_fixture
    write(*,'(A,I0)') 'LDC ', ldc_fixture
    write(*,'(A,I0)') 'LWORK ', lwork
    write(*,'(A,I0)') 'INFO_IN ', 0

    write(*,'(A)') '===A==='
    do i = 1, m
        do j = 1, k
            write(*,'(ES25.17E3)') a(i,j)
        end do
    end do

    write(*,'(A)') '===TAU==='
    do i = 1, k
        write(*,'(ES25.17E3)') tau(i)
    end do

    write(*,'(A)') '===C==='
    do i = 1, m
        do j = 1, n
            write(*,'(ES25.17E3)') c(i,j)
        end do
    end do

    call dormlq(side, trans, m, n, k, a, lda, tau, c, ldc, work_dormlq, lwork, info)

    write(*,'(A)') '===INFO==='
    write(*,'(I0)') info

    write(*,'(A)') '===C_OUT==='
    do i = 1, m
        do j = 1, n
            write(*,'(ES25.17E3)') c(i,j)
        end do
    end do

    write(*,'(A)') '===WORK_OUT==='
    do i = 1, lwork
        write(*,'(ES25.17E3)') work_dormlq(i)
    end do

end program
