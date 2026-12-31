#ifndef COLORLISP_SCANNER_ARRAY_H_
#define COLORLISP_SCANNER_ARRAY_H_

#include <assert.h>
#include "../tree-sitter/src/array.h"

// Older scanners can use the inserted element as the value of array_push.
#undef array_push
#define array_push(self, element)                                      \
  ((self)->contents = _array__cast(self, _array__grow(                 \
     (self)->contents, (self)->size, &(self)->capacity,                 \
     1, array_elem_size(self))),                                       \
   (self)->contents[(self)->size++] = (element))

#endif
