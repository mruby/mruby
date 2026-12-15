#ifndef MRC_COMPILE_H
#define MRC_COMPILE_H

#include "mrc_ccontext.h"
#include "mrc_irep.h"

MRC_BEGIN_DECL

mrc_irep *mrc_load_file_cxt(mrc_ccontext *c, const char **filenames, uint8_t **source);
mrc_irep *mrc_load_string_cxt(mrc_ccontext *c, const uint8_t **source, size_t length);

/* Called by mrc_load_string_cxt_hook() with the tree of a source that
   parsed without errors, before the code is generated.  The tree is
   Prism's, read-only, and valid only during the call.  Answer TRUE to
   compile it, FALSE to stop the load. */
typedef mrc_bool (*mrc_ast_hook_f)(mrc_ccontext *c, const mrc_node *root, void *user_data);
mrc_irep *mrc_load_string_cxt_hook(mrc_ccontext *c, const uint8_t **source, size_t length,
                                   mrc_ast_hook_f hook, void *user_data);

MRC_END_DECL

#endif /* MRC_COMPILE_H */
