# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2023-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''This module contains a singleton class that manages information about
which module is contained in which file (including full location). '''


from __future__ import annotations

import copy
import logging
import os
import re
from collections import OrderedDict
from collections.abc import Iterable
from difflib import SequenceMatcher
from pathlib import Path
from typing import cast

from psyclone.errors import InternalError
from psyclone.parse.file_info import FileInfo
from psyclone.parse.module_info import ModuleInfo, ModuleInfoError
from psyclone.parse.utils import ParseError
from psyclone.psyir.nodes import Container, Node, Routine


class ModuleManager:
    """
    This class implements a singleton that manages module
    dependencies. It should not be created directly.
    Use `ModuleManager.get()` instead.

    :param cache_active: Whether to use (`True`) or
        disable (`False`) caching
    :param cache_path: Path to the cache directory. If `None`, the
        cache file will be created in the same directory as the source
        file with a new file ending `.psycache`.
    """

    # Class variable to store the singleton instance
    _instance = None

    # How similar a file name must be to a module name to trigger reading
    # of the file.
    _threshold_similarity = 0.7

    @staticmethod
    def get(cache_active: bool | None = None,
            cache_path: Path | None = None):
        '''Static function that if necessary creates and returns the singleton
        ModuleManager instance.
        '''
        if not ModuleManager._instance:
            ModuleManager._instance = ModuleManager()

        return ModuleManager._instance

    @staticmethod
    def find_kernel_file(
            module_name: str,
            kernel_paths: Iterable[str | Path],
            alg_filename: str | Path | None = None,
    ) -> str:
        """Locate a kernel source file by its module-based filename.

        This independent lookup does not inspect module declarations or use
        or update the manager's caches, search paths or ignore settings.

        Explicit kernel paths are searched recursively. With no kernel paths,
        the search is limited to the directory containing the algorithm file
        or, if no algorithm filename is supplied, the current working
        directory. Neither fallback searches subdirectories.

        :param module_name: name of the kernel module.
        :param kernel_paths: directories in which to search.
        :param alg_filename: associated algorithm filename.

        :returns: absolute path of the unique matching file.

        :raises ParseError: if a path is unreadable or the match is not unique.
        """
        search_name = f"{module_name}.f90".lower()
        matches = set()

        # First explore specified kernel_paths
        for kernel_path in kernel_paths:
            search_directory = os.path.abspath(kernel_path)
            if not os.access(search_directory, os.R_OK):
                raise ParseError(
                    f"Supplied kernel search path does not exist or cannot be "
                    f"read: {search_directory}"
                )
            # Recursively check subdirectories
            for root, _, filenames in os.walk(search_directory):
                matches.update(
                    os.path.join(root, filename)
                    for filename in filenames
                    if filename.lower() == search_name
                )

        if not kernel_paths:
            search_directory = (
                os.path.abspath(os.path.dirname(alg_filename))
                if alg_filename else os.getcwd()
            )
            matches.update(
                os.path.join(search_directory, filename)
                for filename in os.listdir(search_directory)
                if filename.lower() == search_name
            )

        if not matches:
            raise ParseError(
                f"Kernel file '{module_name}.[fF]90' not found in "
                f"{search_directory}"
            )
        if len(matches) > 1:
            raise ParseError(
                f"More than one match for kernel file "
                f"'{module_name}.[fF]90' found: {matches}"
            )
        return matches.pop()

    # ------------------------------------------------------------------------
    def __init__(self):
        """
        Set up the module manager. Module manager is actually a singleton
        and should not be created directly. Use `ModuleManager.get()`
        instead.

        """

        if ModuleManager._instance is not None:
            raise InternalError("You need to use 'ModuleManager.get()' "
                                "to get the singleton instance.")

        # Disable caching by default
        self._cache_active = False

        # Path to cache
        self._cache_path: Path | None = None

        # Whether to resolve imports while inspecting another import.
        # It can be a list of specific module names for finer control.
        self._resolve_indirect_imports: bool | Iterable[str] = False

        self._visited_files: dict[Path, FileInfo] = {}

        # The list of all search paths which have not yet all their files
        # checked. It is stored as an ordered dict (there is no standard
        # ordered set in Python) to make it easier to avoid
        # duplicating entries (therefore, the value stored is neither
        # important nor used).
        self._remaining_search_paths: OrderedDict[Path, int] = OrderedDict()
        self._original_search_paths: list[Path] = []

        # Ordered dictionary to lookup file info from file path
        self._filepath_to_file_info: OrderedDict[Path, FileInfo] = \
            OrderedDict()

        # Ordered dictionary to lookup ModuleInfo from a file path
        # Note that there can be multiple modules per file
        self._filepath_to_module_info: OrderedDict[Path, list[ModuleInfo]] = \
            OrderedDict()

        # Dictionary of ModuleInfo objects, indexed by module name
        self._modules: OrderedDict[str, ModuleInfo] = \
            OrderedDict()

        # Modules to be ignored (i.e. no warning will be printed if they are
        # not found)
        self._ignore_modules: set[str] = set()

        # A list of files that will not be read. This can be used if there
        # are several implementations of one module (e.g. a MPI and a non-MPI
        # version) to pick the right one.
        self._ignore_files: set[str] = set()

        # Setup the regex used to find Fortran modules. Have to be careful not
        # to match e.g. "module procedure :: some_sub".
        self._module_pattern = re.compile(r"^\s*module\s+([a-z]\S*)\s*$",
                                          flags=re.IGNORECASE | re.MULTILINE)

        # Files with an extension from this set will be considered
        # when searching for Fortran files
        self._fortran_file_exts = {".F90", ".f90", ".X90", ".x90",
                                   ".F95", ".f95", ".F03", ".f03"}

    @property
    def cache_active(self) -> bool:
        '''
        :returns: whether the parsed files will be cached.
        '''
        return self._cache_active

    @cache_active.setter
    def cache_active(self, value: bool):
        '''
        :param value: specify whether the parsed files will be cached.

        :raises TypeError: if the provided value is not a bool.
        '''
        if not isinstance(value, bool):
            raise TypeError(
                f"'cache_active' must be a bool, but found {type(value)}")
        self._cache_active = value

    @property
    def cache_path(self) -> Path | None:
        '''
        :returns: the path where the cache file will be stored, if it is None
            the file will be created in the same directory as the source file.
        '''
        return self._cache_path

    @cache_path.setter
    def cache_path(self, value: Path | None):
        '''
        :param value: specify the path where the cache file will be stored, if
            None the file will be created in the same directory as the source
            file.

        :raises TypeError: if the provided value is not a Path.
        '''
        if value is not None and not isinstance(value, Path):
            raise TypeError(
                f"'cache_path' must be a Path, but found {type(value)}")
        self._cache_path = value

    @property
    def resolve_indirect_imports(self) -> bool | Iterable[str]:
        '''
        :returns: whether indirect imports will be imported (if found). This
            can be a list of module names to provide finer control.
        '''
        return self._resolve_indirect_imports

    @resolve_indirect_imports.setter
    def resolve_indirect_imports(self, value: bool | Iterable[str]):
        '''
        :param value: specify whether indirect imports will be imported (if
            found). This can be a list of module names for finer control.

        :raises TypeError: if the provided value is not bool or Iterable[str].
        '''
        if not isinstance(value, Iterable | bool):
            raise TypeError(
                f"'resolve_indirect_imports' must be a boolean or an Iterable,"
                f" but found {type(value)}")
        if isinstance(value, Iterable):
            for x in value:
                if not isinstance(x, str):
                    raise TypeError(
                        f"'resolve_indirect_imports' must be an Iterable of "
                        f"str, but found an item of {type(x)}")
        self._resolve_indirect_imports = value

    @property
    def fortran_file_exts(self) -> set[str]:
        '''
        :returns: the set of file extensions that are considered when
            searching for Fortran files.
        '''
        return self._fortran_file_exts

    @fortran_file_exts.setter
    def fortran_file_exts(self, exts: set[str]):
        '''
        :param exts: the set of file extensions that are considered when
            searching for Fortran files.

        :raises TypeError: if the provided value is not a set.
        '''
        if not isinstance(exts, set):
            raise TypeError(
                f"'fortran_file_exts' must be a set, but found "
                f"{type(exts).__name__}"
            )
        self._fortran_file_exts = exts

    # ------------------------------------------------------------------------
    def add_search_path(self,
                        directories: str | Path | list[str | Path],
                        recursive: bool = True) -> None:
        '''If the directory is not already contained in the search path,
        add it. Directory can either be a string, in which case it is a single
        directory, or a list of directories, each one a string.

        :param directories: the directory/directories to add.

        :param recursive: whether recursively all subdirectories should
            be added to the search path.

        :raises RuntimeError: if one of the directories specified is neither
            a string nor a Path.
        '''
        if not isinstance(directories, list):
            # Make sure we always have a list
            dir_list = [directories]
        else:
            dir_list = directories

        for directory in dir_list:
            if not isinstance(directory, str | Path):
                raise TypeError(f"ModuleManager.add_search_path expects a "
                                f"string or Path as directory, got "
                                f"'{directory}', which is "
                                f"' of type '{type(directory).__name__}'.")
            if isinstance(directory, str):
                logging.getLogger(__name__).warning(
                    f"Passing a string ('{directory}') to "
                    f"ModuleManager.add_search_path is deprecated, please "
                    f"use a Path instead.")
            directory = Path(directory)
            if not os.access(directory, os.R_OK):
                raise OSError(f"Directory '{directory}' does not exist or "
                              f"cannot be read.")
            self._remaining_search_paths[directory] = 1
            self._original_search_paths.append(directory)
            if recursive:
                for new_dir in directory.rglob("*"):
                    if new_dir.is_dir():
                        self._remaining_search_paths[new_dir] = 1
                        self._original_search_paths.append(new_dir)

    # ------------------------------------------------------------------------
    def _add_all_files_from_dir(self, directory: Path) -> list[FileInfo]:
        '''This function creates (and caches) FileInfo objects for all files
        with a Fortran file extension in the given directory that have
        not previously been visited. The new FileInfo objects are returned.

        :param directory: the directory containing Fortran files
            to analyse.

        :returns: the FileInfo objects for any files that we have not
            previously visited.

        '''
        new_files = []
        for full_path in directory.iterdir():
            if (full_path.suffix not in self._fortran_file_exts or
                    not full_path.is_file()):
                continue
            if full_path in self._visited_files:
                continue
            # Check if the full path contains an ignore pattern:
            if any(i in str(full_path) for i in self._ignore_files):
                continue
            self._visited_files[full_path] = FileInfo(
                full_path,
                cache_active=self._cache_active,
                cache_path=self._cache_path,
                resolve_imports=self._resolve_indirect_imports)
            new_files.append(self._visited_files[full_path])
        return new_files

    # ------------------------------------------------------------------------
    def _find_module_in_files(
            self,
            name: str,
            file_list: Iterable[FileInfo]) -> None | ModuleInfo:
        '''
        Searches the files represented by the supplied list of FileInfo objects
        to find the one defining the named Fortran module.

        :param name: the name of the module to locate.
        :param file_list: the files to search.

        :returns: information on the file that contains the module or None if
            it wasn't found.

        '''
        mod_info = None
        finfo: FileInfo
        for finfo in file_list:
            # We remove .psycloned extensions, as we consider them identical
            # to the original file when searching for modules
            filename = finfo.basename.replace('.psycloned', '')
            # We only proceed to read a file to check for a module if its
            # name is sufficiently similar to that of the module.
            score = SequenceMatcher(None, filename, name).ratio()
            if score > self._threshold_similarity:
                mod_names = self.get_modules_in_file(finfo)
                if name in mod_names:
                    # We've found the module we want. Create a ModuleInfo
                    # object for it and cache it.
                    mod_info = ModuleInfo(name, finfo)
                    self._modules[name] = mod_info
                    # A file that has been (or does not require)
                    # preprocessing always takes precedence.
                    if self._doesnt_need_preprocessing(finfo.filepath):
                        return mod_info
        return mod_info

    # ------------------------------------------------------------------------
    def add_ignore_module(self, module_name: str) -> None:
        '''Adds the specified module name to the modules to be ignored.

        :param module_name: name of the module to ignore.

        '''
        self._ignore_modules.add(module_name.lower())

    # ------------------------------------------------------------------------
    def add_ignore_file(self, substring: str) -> None:
        '''
        Adds a substring to the list of files to ignore. Any file that includes
        one of these strings in its full path will not be parsed or added.
        '''
        self._ignore_files.add(substring)

    # ------------------------------------------------------------------------
    def ignores(self) -> set[str]:
        ''':returns: the set of modules to ignore.

        '''
        return self._ignore_modules

    def add_files(self,
                  filepaths: str | Path | Iterable[str | Path]
                  ) -> None:
        """Utility to add multiple files to the ModuleManager.
        Any file already found to be present in the ModuleManager is skipped.

        :param filepaths: Filename or list of filenames
        """

        if isinstance(filepaths, str | Path):
            filepaths = [filepaths]

        for filepath in filepaths:
            filepath = Path(filepath)
            if filepath in self._filepath_to_file_info:
                # Already loaded => skip
                continue

            self._filepath_to_file_info[filepath] = FileInfo(
                filepath,
                cache_active=self._cache_active,
                cache_path=self._cache_path,
            )

    def load_all_source_files(self) -> None:
        """Routine to load the source of all files previously added
        to the module manager

        """

        fileinfo: FileInfo
        for fileinfo in self._filepath_to_file_info.values():
            fileinfo.get_source_code()

    def create_all_fparser_trees(self) -> None:
        """
        Routine to load the fparser tree of all files added
        to the module manager

        """

        fileinfo: FileInfo
        for fileinfo in self._filepath_to_file_info.values():
            fileinfo.get_fparser_tree()

    def create_all_psyir_nodes(self) -> None:
        """
        Routine to create the psyir nodes of all files added
        to the module manager

        """

        fileinfo: FileInfo
        for fileinfo in self._filepath_to_file_info.values():
            fileinfo.get_psyir()

    def load_all_module_infos(
            self,
            error_if_file_already_processed: bool = False,
            error_if_module_already_processed: bool = False,
    ):
        """Load the module info using psyir nodes for all FileInfo objects
        in the ModuleManager.

        :param error_if_file_already_processed: If `True`, raise an error
            if a file was already processed.
        :param error_if_module_already_processed: If `True`, raise an error
            if a module was already processed.

        :raises KeyError: If module was already processed if
            error_if_file_already_processed is `True`

        """
        logger = logging.getLogger(__name__)

        # iterate over all file infos and load psyir
        file_info: FileInfo
        for file_info in self._filepath_to_file_info.values():

            logger.info(
                f"Loading module information for "
                f"file '{file_info.filepath}'")

            psyir_node: Node = file_info.get_psyir()

            # Collect all module infos in this list
            module_info_in_file: list[ModuleInfo] = []

            # Walk over containers and add respective module information
            container_node: Container
            for container_node in psyir_node.walk(
                Container, stop_type=Routine
            ):
                # pylint: disable=unidiomatic-typecheck
                if type(container_node) is not Container:
                    # Sort out types which are not exactly of
                    # type 'Container', e.g., 'FileContainer'
                    continue

                container_name: str = container_node.name.lower()

                if container_name in self._modules.keys():
                    if error_if_module_already_processed:
                        raise KeyError(
                            f"Module '{container_name}' already processed"
                        )
                    logger.info(
                        f"Module '{container_name}' already processed"
                    )
                    continue

                module_info = ModuleInfo(
                    container_name, file_info, container_node
                )
                module_info_in_file.append(module_info)

                self._modules[container_name] = module_info

            filepath = file_info.filepath

            if filepath in self._filepath_to_module_info.keys():
                if error_if_file_already_processed:
                    raise KeyError(f"File '{filepath}' already processed")
                logger.info(f"File '{filepath}' already processed")

                continue

            self._filepath_to_module_info[filepath] = module_info_in_file

    @property
    def all_module_infos(self) -> list[ModuleInfo]:
        """
        :returns: list of all module infos.
        """
        return list(self._modules.values())

    @property
    def all_file_infos(self) -> list[FileInfo]:
        """
        :returns: List of all FileInfo objects.
        """
        return list(self._filepath_to_file_info.values())

    def _doesnt_need_preprocessing(self, filename: Path) -> bool:
        """Returns True if the file with the given filename
        doesn't need preprocessing."""
        # The current method is just to check that the file extension
        # is a lower-case Fortran file extension and doesn't begin
        # with '.x'. (The latter condition is present to preserve
        # previous behaviour, although it's unclear if that behavior
        # is indeed desired.)
        ext = filename.suffix
        return (ext in self._fortran_file_exts and
                ext.islower() and
                not ext.startswith(".x"))

    def get_module_info(self, module_name: str) -> ModuleInfo | None:
        """This function returns the ModuleInfo for the specified
        module.

        :param module_name: Name of the module.

        :returns: object describing the requested module or None if the
            manager has been configured to ignore this module.

        :raises FileNotFoundError: if the module_name is not found in
            either the cached data nor in the search path.

        """
        mod_lower = module_name.lower()

        if mod_lower in self._ignore_modules:
            return None

        # First check if we have already seen this module. We only end the
        # search early if the file we've found does not require pre-processing.
        mod_info = self._modules.get(mod_lower, None)
        if mod_info and self._doesnt_need_preprocessing(mod_info.filepath):
            return mod_info
        old_mod_info = mod_info
        # Are any of the files that we've already seen a good match?
        mod_info = self._find_module_in_files(mod_lower,
                                              self._visited_files.values())
        if mod_info and self._doesnt_need_preprocessing(mod_info.filepath):
            return mod_info
        old_mod_info = mod_info

        # If not, check the search paths. To avoid frequent accesses to
        # the directories, we search directories one at a time, and
        # add the list of all files in that directory to our cache
        # `_visited_files`.
        while self._remaining_search_paths:
            # Get the first element from the search path list:
            directory, _ = self._remaining_search_paths.popitem(last=False)
            new_files = self._add_all_files_from_dir(directory)
            mod_info = self._find_module_in_files(mod_lower, new_files)
            if mod_info:
                return mod_info

        if old_mod_info:
            return old_mod_info

        searched = ", ".join(str(i) for i in self._original_search_paths)
        raise FileNotFoundError(f"Could not find source file for module "
                                f"'{module_name}' in any of the directories "
                                f"'{searched}'. "
                                f"You can add search paths using the '-d' "
                                f"command line option.")

    # ------------------------------------------------------------------------
    def get_modules_in_file(self, finfo: FileInfo) -> list[str]:
        '''
        Uses a regex search to find all modules defined in the file with the
        supplied name.

        :param finfo: object holding information on the file to examine.

        :returns: the names of any modules present in the supplied file.

        '''
        # TODO #2597: perhaps use the fparser FortranReader here as this regex
        # could be defeated by e.g.
        #   module &
        #    my_mod
        # `finfo.get_source_code()` will read the file if it hasn't already
        # been cached.
        mod_names = self._module_pattern.findall(finfo.get_source_code())

        return [name.lower() for name in mod_names]

    def get_all_dependencies_recursively(
            self,
            all_mod_names: list[str],
    ) -> OrderedDict[str, list[str]]:
        '''This function collects recursively all module dependencies
        for any of the modules in the ``all_mod_names`` set. I.e. it will
        add all modules used by any module listed in ``all_mod_names``,
        and any modules used by the just added modules etc. In the end,
        it will return a dictionary that for each module lists which
        modules it depends on. This dictionary will be complete,
        i.e. all modules that are required for the original set of modules
        (and that could be found) will be a key in the dictionary. It will
        include the original set of modules as well.

        If a module cannot be found (e.g. its path was not given to the
        ModuleManager, or it might be a system module for which the sources
        are not available), a message will be printed, and this module will
        be ignored (i.e. not listed in any dependencies).
        # TODO 2120: allow a choice to abort or ignore.

        :param all_mod_names: the set of all module names for which
            to collect module dependencies.

        :returns: an ordered dictionary with all modules that are required
            (directly or indirectly) for the modules in ``all_mod_names``.
        '''

        # This contains the mapping from each module name to the
        # list of the dependencies and is returned as result:
        module_dependencies: OrderedDict[str, list[str]] = OrderedDict()

        # Work on a copy to avoid modifying the caller's set:
        todo = all_mod_names.copy()

        # This list contains all module names that could not be found
        # (to avoid adding them to the todo list again)
        not_found = set()

        while todo:
            # Pick one (random) module to handle (convert to lowercase
            # in case that the code use inconsistent capitalisation)
            module = todo.pop().lower()

            # Ignore any modules that we were asked to ignore
            if module in self.ignores():
                continue
            try:
                mod_info = self.get_module_info(module)
                # mod_info is only None if it is ignored, which is already
                # tested 3 lines above. So make mypy happy:
                mod_info = cast(ModuleInfo, mod_info)
                mod_deps = mod_info.get_used_module_names()
            except (FileNotFoundError, ModuleInfoError):
                if module not in not_found:
                    # We don't have any information about this module,
                    # ignore it.
                    # TODO 2120: allow a choice to abort or ignore.
                    print(f"Could not find module '{module}'.")
                    not_found.add(module)
                    # Remove this module as dependencies from any other
                    # module in our todo list, so the final result will
                    # only contain known modules
                    for list_dep in module_dependencies.values():
                        if module in list_dep:
                            list_dep.remove(module)
                continue

            # Remove all dependencies which we don't know anything about:
            mod_deps = [x for x in mod_deps if x not in not_found]

            # Add the dependencies of `module` to the result dictionary:
            module_dependencies[module] = mod_deps

            # Remove all dependencies from the list of new dependencies
            # of `module` that have already been handled:
            module_dependencies_keys = module_dependencies.keys()
            new_deps: list[str]
            new_deps = [x for x in mod_deps
                        if x not in module_dependencies_keys]

            # Then append these really new modules to the list of modules
            # that still need to be handled
            for dep in new_deps:
                if dep not in todo:
                    todo.append(dep)

        return module_dependencies

    # -------------------------------------------------------------------------
    def sort_modules(
        self, module_dependencies: dict[str, set[str]]
    ) -> list[str]:
        '''This function sorts the given dependencies so that all
        dependencies of a module are before any module that
        needs it. Input is a dictionary that contains all modules to
        be sorted as keys, and the value for each module is the set
        of dependencies that the module depends on.

        :param module_dependencies: the list of modules required as keys,
            with all their dependencies as value.

        :returns: the sorted list of modules.

        '''
        result = []

        # Create a copy to avoid modifying the callers data structure:
        todo = copy.deepcopy(module_dependencies)

        # Consistency check: test that all dependencies listed are also
        # a key in the list, otherwise there will be a dependency that
        # breaks sorting. If an unknown dependency is detected, print
        # a warning, and remove it (otherwise no sort order could be
        # determined).
        dep: str
        dependencies: set[str]
        for module, dependencies in todo.items():
            # Take a copy so we can modify the original set of dependencies:
            dependencies_copy = dependencies.copy()
            for dep in dependencies_copy:
                if dep in todo:
                    continue
                # Print a warning if this module is not supposed to be ignored
                if dep not in self.ignores():
                    # TODO 2120: allow a choice to abort or ignore.
                    print(f"Cannot find module `{dep}` which is used by "
                          f"module '{module}'.")
                dependencies.remove(dep)

        while todo:
            # Find one module that has no dependencies, which is the
            # next module to be added to the results.
            for mod, set_dep in todo.items():
                if not set_dep:
                    break
            else:
                # If there is no module without a dependency, there
                # is a circular dependency
                print(f"Circular dependency - cannot sort "
                      f"module dependencies: {todo}")
                # TODO 2120: allow a choice to abort or ignore.
                # In this case pick a module with the least number of
                # dependencies, the best we can do in this case - and
                # it's better to provide all modules (even if they cannot)
                # be sorted, than missing some.
                all_mod_names_sorted = sorted((mod for mod in todo.keys()),
                                              key=lambda x: len(todo[x]))
                mod = all_mod_names_sorted[0]

            # Add the current module to the result and remove it from
            # the todo list.
            result.append(mod)
            del todo[mod]

            # Then remove this module from the dependencies of all other
            # modules:
            for set_dep in todo.values():
                if mod in set_dep:
                    set_dep.remove(mod)

        return result
