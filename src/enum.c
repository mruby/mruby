/*
** enum.c - Enumerable module
**
** See Copyright Notice in mruby.h
*/

#include <mruby.h>

void
mrb_init_enumerable(mrb_state *mrb)
{
  mrb_define_module_id(mrb, MRB_SYM(Enumerable));  /* 15.3.2 */
}
