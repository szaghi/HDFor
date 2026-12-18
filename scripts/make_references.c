/* Write src/tests/files/references_revised.h5: references in the encoding of HDF5 1.12 and later (H5R_OBJECT2,
 * H5R_DATASET_REGION2, H5R_ATTR), which h5py does not write. Built with the h5cc of HDF5 1.12 or later:
 *
 *   h5cc -o make_references scripts/make_references.c && ./make_references src/tests/files/references_revised.h5
 *
 * The objects are those of references.h5 (scripts/make_files.py): /group, /group/grid (5 by 6 integers), /line (10 reals).
 */
#include <hdf5.h>
#include <stdlib.h>

int main(int argc, char **argv) {
    hid_t   file, group, space, grid, line, refs_space, refs;
    hsize_t dims[2] = {5, 6}, ldims[1] = {10}, n[1] = {4}, start[2] = {1, 2}, count[2] = {2, 3};
    int     values[30];
    double  reals[10];
    H5R_ref_t r[4];
    for (int i = 0; i < 30; i++) values[i] = i;
    for (int i = 0; i < 10; i++) reals[i] = i;
    hid_t dcpl = H5Pcreate(H5P_DATASET_CREATE), gcpl = H5Pcreate(H5P_GROUP_CREATE); /* no times: the same bytes each run */
    H5Pset_obj_track_times(dcpl, 0);
    H5Pset_obj_track_times(gcpl, 0);
    hid_t fcpl = H5Pcreate(H5P_FILE_CREATE), fapl = H5Pcreate(H5P_FILE_ACCESS);
    H5Pset_obj_track_times(fcpl, 0);                                   /* the root group too */
    H5Pset_libver_bounds(fapl, H5F_LIBVER_V114, H5F_LIBVER_V114);      /* superblock 3, as references.h5 */
    file  = H5Fcreate(argc > 1 ? argv[1] : "references_revised.h5", H5F_ACC_TRUNC, fcpl, fapl);
    group = H5Gcreate2(file, "group", H5P_DEFAULT, gcpl, H5P_DEFAULT);
    space = H5Screate_simple(2, dims, NULL);
    grid  = H5Dcreate2(file, "group/grid", H5T_STD_I32LE, space, H5P_DEFAULT, dcpl, H5P_DEFAULT);
    H5Dwrite(grid, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, H5P_DEFAULT, values);
    H5Sclose(space);
    space = H5Screate_simple(1, ldims, NULL);
    line  = H5Dcreate2(file, "line", H5T_IEEE_F64LE, space, H5P_DEFAULT, dcpl, H5P_DEFAULT);
    H5Dwrite(line, H5T_NATIVE_DOUBLE, H5S_ALL, H5S_ALL, H5P_DEFAULT, reals);
    H5Sclose(space);
    {   /* an attribute of the line, for a reference to an attribute */
        hid_t aspace = H5Screate(H5S_SCALAR);
        hid_t a = H5Acreate2(line, "unit", H5T_STD_I32LE, aspace, H5P_DEFAULT, H5P_DEFAULT);
        int   one = 1;
        H5Awrite(a, H5T_NATIVE_INT, &one);
        H5Aclose(a);
        H5Sclose(aspace);
    }
    /* objects: the group, the grid, the line, the attribute of the line */
    H5Rcreate_object(file, "group", H5P_DEFAULT, &r[0]);
    H5Rcreate_object(file, "group/grid", H5P_DEFAULT, &r[1]);
    H5Rcreate_object(file, "line", H5P_DEFAULT, &r[2]);
    H5Rcreate_attr(file, "line", "unit", H5P_DEFAULT, &r[3]);
    refs_space = H5Screate_simple(1, n, NULL);
    refs = H5Dcreate2(file, "objects", H5T_STD_REF, refs_space, H5P_DEFAULT, dcpl, H5P_DEFAULT);
    H5Dwrite(refs, H5T_STD_REF, H5S_ALL, H5S_ALL, H5P_DEFAULT, r);
    H5Dclose(refs);
    for (int i = 0; i < 4; i++) H5Rdestroy(&r[i]);
    /* regions: a box of the grid, points of the grid, all of the line */
    space = H5Dget_space(grid);
    H5Sselect_hyperslab(space, H5S_SELECT_SET, start, NULL, count, NULL);
    H5Rcreate_region(file, "group/grid", space, H5P_DEFAULT, &r[0]);
    {
        hsize_t points[3][2] = {{0, 0}, {2, 3}, {4, 5}};
        H5Sselect_elements(space, H5S_SELECT_SET, 3, (const hsize_t *)points);
        H5Rcreate_region(file, "group/grid", space, H5P_DEFAULT, &r[1]);
    }
    H5Sclose(space);
    space = H5Dget_space(line);
    H5Sselect_all(space);
    H5Rcreate_region(file, "line", space, H5P_DEFAULT, &r[2]);
    H5Sclose(space);
    H5Sclose(refs_space);
    n[0] = 3;
    refs_space = H5Screate_simple(1, n, NULL);
    refs = H5Dcreate2(file, "regions", H5T_STD_REF, refs_space, H5P_DEFAULT, dcpl, H5P_DEFAULT);
    H5Dwrite(refs, H5T_STD_REF, H5S_ALL, H5S_ALL, H5P_DEFAULT, r);
    H5Dclose(refs);
    for (int i = 0; i < 3; i++) H5Rdestroy(&r[i]);
    H5Sclose(refs_space);
    H5Dclose(grid);
    H5Dclose(line);
    H5Gclose(group);
    H5Pclose(fcpl);
    H5Pclose(fapl);
    H5Pclose(dcpl);
    H5Pclose(gcpl);
    H5Fclose(file);
    return 0;
}
