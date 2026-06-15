#include <stdlib.h>
#include "./types.h"

Object cons(Object car, Object cdr) {
  Object* ptr = malloc(sizeof(Object)*2);
  ptr[0] = car;
  ptr[1] = cdr;
  return (Object)mark_cons(ptr);
}

Object car(Object cons) {
  return (Object)((Object*)cons)[0];
}

Object cdr(Object cons) {
  return (Object)((Object*)cons)[1];
}

void setCar(Object cons, Object newCar) {
  Object *_car = &((Object*)cons)[0];
  _car = (Object*)newCar;
}

void setCdr(Object cons, Object newCdr) {
  Object *_cdr = &((Object*)cons)[1];
  _cdr = (Object*)newCdr;
}
