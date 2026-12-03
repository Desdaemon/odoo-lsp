from odoo import models


class Crumb(models.Model):
    _name = 'bakery.crumb'

    def off_an_instance(self):
        peel = 'lemon'
        peel.spl
        #       ^complete split splitlines

    def off_the_class(self):
        str.spl
        #      ^complete split splitlines

    def hovers_off_the_class(self):
        str.split
        #     ^hover id:str-split-on-the-class

    def off_a_receiver_that_spells_no_name(self):
        self.env['bakery.bread'].tally
        #                             ^complete tally


def outside_any_class():
    label = 'fine'
    label.spl
    #        ^complete split splitlines


def reads_the_members_of_a_typed_local():
    weight = 3
    weight.numerator
    #         ^hover id:int-numerator-property
    weight.bit_length
    #         ^hover id:int-bit-length-method
