from setuptools import Extension, setup

setup(
    ext_modules=[
        Extension("nativeext._core", sources=["src/core.c", "src/helpers.c"]),
        Extension("nativeext._text", ["src/text.c"]),
        Extension("nativeext._counter", ["src/counter.c"]),
    ]
)
