all:
	dpkg-buildpackage -b --no-sign rak-meta
	dpkg-scanpackages . /dev/null | tee Packages | xz -9c >| Packages.xz
	touch InRelease
	setfacl -m u:_apt:rx .
	find . -maxdepth 1 -type f -exec setfacl -m u:_apt:r '{}' \;

.PHONY: all
