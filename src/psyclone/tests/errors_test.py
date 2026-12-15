# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2021-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''pytest tests for the errors module.'''

import multiprocessing
import os
import threading
from concurrent.futures import ProcessPoolExecutor, ThreadPoolExecutor

import pytest

from psyclone.errors import InternalError, LazyString, PSycloneError


# LazyString class
def test_lazystring():
    ''' Test the LazyString class works as expected.'''

    def func():
        ''' Utility function to test LazyString behaviour.

        returns: the string "hello"
        rtype: str

        '''
        return "hello"
    lazy_string = LazyString(func)
    assert isinstance(lazy_string, LazyString)
    assert lazy_string._func is func
    assert str(lazy_string) == lazy_string._func()


def test_lazystring_error():
    '''Test the LazyString class raises the expected exceptions.'''
    with pytest.raises(TypeError) as info:
        _ = LazyString("hello")
    assert ("The func argument for the LazyString class should be a function, "
            "but found 'str'." in str(info.value))
    lazy_string = LazyString(lambda: None)
    with pytest.raises(TypeError) as info:
        str(lazy_string)
    assert ("The function supplied to the LazyString class should return a "
            "string, but found 'NoneType'." in str(info.value))


# PSycloneError class

def test_psycloneerror():
    '''Test that the PSycloneError class behaves as expected.'''
    error = PSycloneError("hello")
    assert isinstance(error, PSycloneError)
    assert isinstance(error.value, LazyString)
    assert repr(error) == "PSycloneError()"
    assert str(error) == "PSyclone Error: hello"


def test_psycloneerror_command_line(monkeypatch):
    '''Test that the command line is prepended to the error message (also
    for subclasses) if it has been set.'''
    monkeypatch.setattr(PSycloneError, "command_line", "psyclone a.f90")
    assert (str(PSycloneError("hello")) ==
            "PSyclone command line: psyclone a.f90\nPSyclone Error: hello")
    assert (str(InternalError("oops")) ==
            "PSyclone command line: psyclone a.f90\n"
            "PSyclone internal error: oops")


def _set_command_line_in_child(name: str, barrier) -> tuple[int, str]:
    '''Helper executed in a child process or thread. "A" sets the command
    line after the first barrier, "B" after the second one. This
    must be a module-level function so that it can be pickled.

    :param name: either "A" or "B".
    :param barrier: a barrier shared by both child processes or threads.

    :returns: the process id and the final value of the command line.

    '''
    # Make sure both tasks are running concurrently in different processes.
    barrier.wait()
    if name == "A":
        PSycloneError.command_line = "From A"
    barrier.wait()
    if name == "B":
        PSycloneError.command_line = "From B"
    barrier.wait()
    return os.getpid(), PSycloneError.command_line


def test_psycloneerror_command_line_process_pool():
    '''Test that setting the command line in one process of a
    ProcessPoolExecutor does not affect the other processes.'''
    with multiprocessing.Manager() as manager:
        # Use a timeout to avoid hanging the test suite if something fails.
        barrier = manager.Barrier(2, timeout=30)
        with ProcessPoolExecutor(max_workers=2) as executor:
            future_a = executor.submit(_set_command_line_in_child,
                                       "A", barrier)
            future_b = executor.submit(_set_command_line_in_child,
                                       "B", barrier)
            pid_a, value_a = future_a.result()
            pid_b, value_b = future_b.result()

    assert pid_a != pid_b
    assert value_a == "From A"
    assert value_b == "From B"
    # The parent process must not be affected either.
    assert PSycloneError.command_line == ""


def test_psycloneerror_command_line_thread_pool(monkeypatch):
    '''Test that, in contrast to processes, threads share the command line
    class variable, so the last thread setting it overwrites the value seen
    by all other threads. This test is mostly used to verify that the previous
    test can indeed fail.
    '''
    # Ensure the original value is restored after the test.
    monkeypatch.setattr(PSycloneError, "command_line", "")
    barrier = threading.Barrier(2, timeout=30)
    with ThreadPoolExecutor(max_workers=2) as executor:
        future_a = executor.submit(_set_command_line_in_child, "A", barrier)
        future_b = executor.submit(_set_command_line_in_child, "B", barrier)
        _, value_a = future_a.result()
        _, value_b = future_b.result()

    # Thread B has overwritten the value set by thread A.
    assert value_a == "From B"
    assert value_b == "From B"
    # The main thread shares the value as well.
    assert PSycloneError.command_line == "From B"
