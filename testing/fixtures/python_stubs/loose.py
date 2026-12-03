import json


def loose_completions(data, env):
    what = json.dumps(data)
    #               ^complete dumps
    record = env['bakery.']
    #             ^diag `bakery.` is not a valid model name
    #                    ^complete bakery.almond bakery.bread bakery.cake bakery.crumb bakery.loaf bakery.session
    return what, record
