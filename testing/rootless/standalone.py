import json


def standalone(data):
    encoded = json.dumps(data)
    #                ^dumps
    return encoded
    #        ^encoded
