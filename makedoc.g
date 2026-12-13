##  this creates the documentation, needs: GAPDoc and AutoDoc packages, pdflatex
##  
##  Call this with GAP from within the package directory.
##

if fail = LoadPackage("AutoDoc", ">= 2019.07.17") then
    Error("AutoDoc 2019.07.17 or newer is required");
fi;

AutoDoc(rec(
    scaffold := rec(
        includes := [
            "intro.xml",
            "install.xml",
            "basic.xml",
            "hash.xml",
            "cache.xml",
            "random.xml",
            "search.xml",
            "avl.xml",
            "bysuborbit.xml",
            "quotfinder.xml",
            "examples.xml",
        ],
        bib := "orb",
    ),
    extract_examples := true,
));
