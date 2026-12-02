#include "projection_generated.h"

int main(void)
{
    ocamlcc_embedded_value pair =
        ocamlcc_embedded_Projection_run(ocamlcc_embedded_int(11), ocamlcc_embedded_int(17));
    if (ocamlcc_embedded_measure().live != 1 ||
        ocamlcc_embedded_to_int(ocamlcc_embedded_field(pair, 0)) != 11 ||
        ocamlcc_embedded_to_int(ocamlcc_embedded_field(pair, 1)) != 17)
        return 1;
    ocamlcc_embedded_release(pair);
    return ocamlcc_embedded_measure().live != 0;
}
