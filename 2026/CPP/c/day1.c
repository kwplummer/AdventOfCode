#include <glib.h>
#include <stdio.h>

typedef struct {
    int first;
    int second;
} Pair;


gint compare(gconstpointer l, gconstpointer r)
{
    Pair *lPair = *(Pair**)l;
    Pair *rPair = *(Pair**)r;
    return rPair->second - lPair->second;
}

int main(void) {
    FILE *input = fopen("../../input/day1.txt", "r");
    GHashTable *map = g_hash_table_new(g_direct_hash, g_direct_equal);
    
    int line;
    while(fscanf(input, "%d\n", &line) == 1)
    {
        gpointer ptr = g_hash_table_lookup(map, GINT_TO_POINTER(line));
        if(ptr)
        {
            g_hash_table_insert(map, GINT_TO_POINTER(line), GINT_TO_POINTER((1+GPOINTER_TO_INT(ptr))));
        }
        else
        {
            g_hash_table_insert(map, GINT_TO_POINTER(line), GINT_TO_POINTER(1));
        }
    }
    fclose(input);

    GArray *items = g_array_new(FALSE, FALSE, sizeof(Pair*));
    GHashTableIter iter;
    gpointer key, value;

    g_hash_table_iter_init(&iter, map);
    while(g_hash_table_iter_next(&iter, &key, &value))
    {
        Pair *pair = malloc(sizeof(Pair));
        pair->first = GPOINTER_TO_INT(key);
        pair->second = GPOINTER_TO_INT(value);
        g_array_append_val(items, pair);
    }
    g_hash_table_destroy(map);
    g_array_sort(items, compare);
    
    int solutionOne = 1;
    int solutionTwo = 1;
    for (guint i = 0; i < items->len; i++) {
        Pair *pair = g_array_index(items, Pair*, i);
        if (i < 3)
        {
            solutionOne *= pair->first;
        }
        if (i >= (items->len - 3))
        {
            solutionTwo *= pair->first;
        }
        free(pair);
    }
    printf("Answers: %d and %d\n", solutionOne, solutionTwo);
    g_array_unref(items);
    return 0;
}

