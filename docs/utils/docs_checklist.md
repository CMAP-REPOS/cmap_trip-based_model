# [ ] Docstrings

## [] for packages
- [] are placed at the top of the package’s __init__.py file.
- [] include a brief description of the package and its purpose.

## [ ] for modules
- [ ] are placed at the top of the file, even before any imports.
- [ ] include a brief description of the module and its purpose.

## [ ] for classes
- [ ] are placed immediately following the class.
- [ ] include a brief summary of its purpose and behavior.
- [ ] include anything related to the interface for subclassers, if the class is intended to be subclassed.
- [ ] include class constructor parameters within the __init__ class method docstring.

## [ ] for class properties
- [ ] are placed immediately following the property.
- [ ] include a brief description of the property.

## [ ] for class methods
- [ ] are placed immediately following the class method.
- [ ] include a brief description of what the method is and what it’s used for.
- [ ] include any parameters (both required and optional) that are passed, including keyword arguments.
- [ ] label any parameters that are considered optional or have a default value.
- [ ] include any side effects that occur when executing the method.
- [ ] include any exceptions that are raised.
- [ ] include any restrictions on when the method can be called.

## [ ] for module functions
- [ ] are placed immediately following the function.
- [ ] include a brief description of what the function is and what it’s used for.
- [ ] include any parameters (both required and optional) that are passed, including keyword arguments.
- [ ] label any parameters that are considered optional.
- [ ] include any side effects that occur when executing the function.
- [ ] include any exceptions that are raised.
- [ ] include any restrictions on when the function can be called.

## [ ] for module objects
- [ ] are placed immediately following the object.
- [ ] include a brief description of what the object is, including its type.

## [ ] for scripts
- [ ] are placed at the top of the file.
- [ ] include how to use the script.
- [ ] omit parameter-specific documentation if it's been correctly documented using [`argparse`](https://realpython.com/command-line-interfaces-python-argparse/) or  a similar tool.
- [ ] list any custom or third-party imports.


# [ ] Documentation files
- [ ] are placed in the project root directory with the following layout:
```
project_root/
|---- src/  # project source code
|---- docs/ 
|---- README.md 
|---- HOW_TO_CONTRIBUTE.md
|---- examples.py
```

## for private projects
- [ ] include a README Markdown file that contains a brief summary of the project, its purpose, and any special requirements for installation or operating the project.
- [ ] include an examples.py script file that gives simple examples of how to use the project.

## for shared projects
- [ ] include a README Markdown file that contains a brief summary of the project, its purpose, any special requirements for installing or operating the project, and any major changes since the previous version.
- [ ] include an examples.py script file that gives simple examples of how to use the project.
- [ ] include a HOW_TO_CONTRIBUTE Markdown file that describes how new contributors to the project can start contributing.

## for public and open source projects
- [ ] include a README Markdown file that contains a brief summary of the project, its purpose, any special requirements for installing or operating the project, any major changes since the previous version, and links to further documentation, bug reporting, and any other important information for the project.
- [ ] include a HOW_TO_CONTRIBUTE Markdown file that describes how new contributors to the project can help develop new features, fix known issues, add documentation, add new tests, or report issues.
- [ ] include a docs directory that contains
  - [ ] tutorials that take the reader by the hand through a series of steps to complete a project (or meaningful exercise). Geared towards the user’s learning.
  - [ ] how-to guides that take the reader through the steps required to solve a common problem (problem-oriented recipes).
  - [ ] references -- technical descriptions of the machinery and how to operate it (key classes, functions, APIs, and so forth). Think Encyclopedia article.
  - [ ] explanations -- discussions that clarify and illuminate a particular topic. Geared towards understanding.


Source: https://realpython.com/documenting-python-code/
