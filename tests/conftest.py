import glob
from pathlib import Path

BASE_DIR = Path(__file__).parent.resolve()


CATEGORIES_CODE = {
    "base": {
        "good": 0,
    },
    "explicit": {
        "good": 0,
    },
    "renamed": {
        "good": 0,
    },
    "linearized": {
        "good": 0,
    },
    "typed": {
        "good": 0,
    },
    "c_program": {
        "good": 0,
    },
}


def pytest_addoption(parser):
    parser.addoption("--binaries-directory", action="store", default=BASE_DIR)
    parser.addoption("--runtime-directory", action="store")


def pytest_generate_tests(metafunc):
    category = metafunc.definition.originalname.removeprefix("test_")
    category_codes = CATEGORIES_CODE[category]

    binaries_directory = metafunc.config.option.binaries_directory
    if "binaries_directory" in metafunc.fixturenames and binaries_directory is not None:
        metafunc.parametrize("binaries_directory", [binaries_directory])

    runtime_directory = metafunc.config.option.runtime_directory
    if "runtime_directory" in metafunc.fixturenames and runtime_directory is not None:
        metafunc.parametrize("runtime_directory", [runtime_directory])

    if "testcase" in metafunc.fixturenames:
        testcases = []
        for type, code in category_codes.items():
            files_dir = BASE_DIR / "files" / type
            for child in glob.glob(f"{files_dir}/**/*.plgr", recursive=True):
                test_path = child.removesuffix(".plgr")
                test_name = test_path.removeprefix(f"{files_dir}/").replace("/", "::")
                testcases.append(
                    {
                        "name": test_name,
                        "category": category,
                        "path": test_path,
                        "code": code,
                    }
                )

        metafunc.parametrize("testcase", testcases)


def pytest_itemcollected(item):
    item._nodeid = ""

    category = item.originalname.removeprefix("test_")
    testcase = item.callspec.params.get("testcase")

    if testcase:
        item._nodeid = f"{category}::{testcase['name']}"
