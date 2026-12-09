# post

# merge chunks

- AE3 C-driven spinup:
```
Rscript ~/scripts/r/post/merge_chunks.r \
     dir=/albedo/work/user/cdanek/post/AWI-ESM-3-REcoM/fldmean,/albedo/work/user/cdanek/post/AWI-ESM-3-REcoM/fldint,/albedo/work/user/cdanek/post/AWI-ESM-3-REcoM/volint \
     exp=AWI-ESM3-CC-LR-CMIP7-Spinup,AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230,AWI-ESM3-CC-LR-CMIP7-Spinup_v352_from2690 \
     expout=AE3CC_pi
     dry=T # force=T
```

