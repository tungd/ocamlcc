#include "projection_generated.h"

int main(int argc, char **argv)
{
    if (argc == 2) {
        static ocamlcc_embedded_value outside[8] = {1, 1};
        ocamlcc_embedded_value field = ocamlcc_embedded_int(1);
        ocamlcc_embedded_value block = ocamlcc_embedded_block(1, &field);
        switch (argv[1][0]) {
        case '0': ocamlcc_embedded_retain(0); break;
        case 'o': ocamlcc_embedded_retain((uintptr_t)outside); break;
        case 'i': ocamlcc_embedded_retain(block + sizeof(ocamlcc_embedded_value)); break;
        case 'm': ocamlcc_embedded_retain(block + 2); break;
        default: return 2;
        }
        return 0;
    }

    ocamlcc_embedded_value pair =
        ocamlcc_embedded_Projection_run(ocamlcc_embedded_int(11), ocamlcc_embedded_int(17));
    if (ocamlcc_embedded_measure().live != 1 ||
        ocamlcc_embedded_to_int(ocamlcc_embedded_field(pair, 0)) != 11 ||
        ocamlcc_embedded_to_int(ocamlcc_embedded_field(pair, 1)) != 17)
        return 1;
    ocamlcc_embedded_release(pair);
    return ocamlcc_embedded_measure().live != 0;
}
