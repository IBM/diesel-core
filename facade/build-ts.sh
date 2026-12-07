#!/bin/bash

npm i && \
npm -w ts-facade run build && \
npm -w ts-facade-tests test