package vct.test.integration.examples

import vct.test.integration.helper.VercorsSpec

class CPPSpec extends VercorsSpec {
  // extract_body is only for GPU kernels; before a loop it used to be ignored
  vercors should error withCode "parseError" in "extract_body before a loop" cpp
"""
/*@ context a != nullptr;
    context Perm(a[0], write);*/
void f(int* a) {

  int j = 0;
  /*@ extract_body
   loop_invariant Perm(a[0], write); */
  while (j < 4) {
    a[0] = a[0] + 1;
  }
}
"""

  // Contract clauses after extract belong to the loop that follows
  vercors should verify using silicon in "Extract with the loop invariant in the same comment" cpp
"""
//@ context a != nullptr ** \pointer_length(a) == 1 ** Perm(a[0], write);
//@ requires a[0] == 0;
//@ ensures a[0] == 4;
void f(int* a) {
  /*@ extract
    loop_invariant 0 <= j && j <= 4;
    loop_invariant a != nullptr ** \pointer_length(a) == 1 ** Perm(a[0], write);
    loop_invariant a[0] == j; @*/
  for (int j = 0; j < 4; j++) {
    a[0] = a[0] + 1;
  }
}
"""

  vercors should verify using silicon example "concepts/cpp/Arrays.cpp"
  vercors should verify using silicon example "concepts/cpp/Conditionals.cpp"
  vercors should verify using silicon example "concepts/cpp/Loops.cpp"
  vercors should verify using silicon example "concepts/cpp/Namespaces.cpp"
  vercors should error withCode "noSuchName" example "concepts/cpp/NamespacesDoNotFindWithoutNamespacePrefix.cpp"
  vercors should verify using silicon example "concepts/cpp/Operators.cpp"
  vercors should verify using silicon example "concepts/cpp/Pointers.cpp"
  vercors should verify using silicon example "concepts/cpp/Scoping.cpp"
  vercors should verify using silicon example "concepts/cpp/Types.cpp"

  vercors should verify using silicon example "concepts/cpp/methods/AbstractMethod.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/ContextAndContextEverywhere.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/Decreases.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/GhostMethodsAndVariables.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/GhostParamsAndResults.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/InlineFunction.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/Overloading.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/Permissions.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/Predicates.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/PureGhostMethod.cpp"

  vercors should error withCode "preprocessorError" in "Source file with preprocessor error" cpp
  """
  #define foo(
  """

  vercors should verify using silicon in "Character literal" cpp
  """
  char a = 'a';
  char b = '\u0062';
  """

  vercors should error withCode "parseError" in "Multicharacter literal" cpp
  """
  char c = 'bad!';
  """

  vercors should error withCode "parseError" in "Unrepresentable character literal" cpp
  """
  char d = 'é';
  """
}