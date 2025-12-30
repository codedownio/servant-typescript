interface IBook {
  bookId: number;
  title: string;
  author: string;
  quantity: number;
}

interface INewBook {
  nbTitle: string;
  nbAuthor: string;
  nbQuantity: number;
}

type Book = IBook;

type Choose = "Ch1" | "Ch2";

type INoContent = void[];

type NewBook = INewBook;

type NoContent = INoContent;