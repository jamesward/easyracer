Easy Racer Python RxPy
----------------------

Setup:
```
nix-shell
ulimit -n 16000
```

Run all scenarios against a manually started scenario server on `localhost:8080`:
```
python main.py
```

Run one scenario:
```
python main.py 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh python main.py
```
