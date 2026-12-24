DICT_NAME = Webster1913
DICT_SRC_PATH = Webster1913.xml
CSS_PATH = Webster1913.css
PLIST_PATH = Webster1913.plist
PYTHON ?= python3
BUILD_SCRIPT ?= ../../scripts/build_apple_dict.py

all:
	$(PYTHON) "$(BUILD_SCRIPT)" $(DICT_NAME) $(DICT_SRC_PATH) $(CSS_PATH) $(PLIST_PATH) -o objects

install: all
	mkdir -p "$(HOME)/Library/Dictionaries"
	rm -rf "$(HOME)/Library/Dictionaries/Webster1913.dictionary"
	cp -R objects/Webster1913.dictionary "$(HOME)/Library/Dictionaries/"

clean:
	rm -rf objects