class AverRuntimeError(Exception):
    """An error in the running Aver program (as opposed to a VM bug)."""

    def __init__(self, msg):
        self.msg = msg
